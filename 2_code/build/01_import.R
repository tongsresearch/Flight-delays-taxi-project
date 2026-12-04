# 01_import.R — read the TLC trip and fare files and pair them.     Rscript 2_code/build/01_import.R <year> [months]
#
# Input : FOIL<year>.zip, which holds twelve monthly trip files and twelve monthly fare files. It is looked for in
#         1_raw_data/ and otherwise in the folder above the package folder (FOIL_DIR in config.R).
#
# Output: <DATA>/<year>/staging/month=MM/driver_bucket=B/*.parquet
#         One row per trip record. Nothing is dropped and nothing is judged here; screening is step 3.
#           source_month, source_row     the month file and the row in it (1 = first row after the header).
#                                        Together they are the key of a trip record in every later step.
#           driver_id, vehicle_id        anonymised licence and medallion, prefixed with the year.
#                                        The TLC anonymised each year separately: a driver cannot be followed across years.
#           pickup_local, dropoff_local  New York wall-clock times as recorded
#           pickup_time_status, dropoff_time_status      unique | unparsed | out_of_range | nonexistent | ambiguous
#           pickup_utc_s, dropoff_utc_s  the same instants in UTC seconds; missing unless the status is 'unique'
#           vendor_id, payment_type, and the trip and fare fields as numbers (TRIP_NUMBERS, FARE_NUMBERS)
#         <DATA>/<year>/import_counts.csv   one row per month
#
# Rules : 1. Pairing. A trip and its fare are one record written to two files. Row r of the trip file and row r
#            of the fare file are the same record: the two files must have the same number of rows and the same
#            medallion, licence, vendor and pickup time on every row, or the run stops. (Those four fields do not
#            identify a record on their own: in early 2012 one vendor recorded minutes, not seconds.)
#         2. Time. Recorded times carry no time zone. A time in the hour that does not exist in March, or in the
#            hour that occurs twice in November, has no single UTC instant and gets none.
#
# Checks: a. the conversion to UTC equals R's time-zone database at every half-hour of the year;
#         b. the rows read equal the lines of the text file;
#         c. the first, middle and last source_row of each file are the lines at those positions in the text file.
source('2_code/config.R')
yr <- year_arg()
next_yr <- as.integer(yr) + 1L
months <- as.integer(commandArgs(TRUE)[-1L])            # optional: only these months (default: all twelve)
if (!length(months)) months <- 1:12
stopifnot(months %in% 1:12)

zip_file <- file.path(FOIL_DIR, sprintf('FOIL%s.zip', yr))
stopifnot(file.exists(zip_file))
work    <- year_dir(yr, 'unzip')
staging <- year_dir(yr, 'staging')
unlink(work, recursive = TRUE)
dir.create(work, recursive = TRUE)
dir.create(staging, showWarnings = FALSE)

con <- open_db(file = file.path(work, 'import.duckdb'))   # a month of text does not fit in memory

# ---- 1. New York time for this year, as SQL -----------------------------------------------------------------
# Eastern time is UTC-4 between the two clock changes and UTC-5 otherwise.
clocks <- CLOCK_CHANGE[[yr]]
run(con, "
  CREATE MACRO time_status(x) AS CASE
    WHEN x IS NULL                                                                  THEN 'unparsed'
    WHEN x < TIMESTAMP '{year}-01-01' OR x >= TIMESTAMP '{next_year}-01-02'         THEN 'out_of_range'
    WHEN x >= TIMESTAMP '{forward} 02:00:00' AND x < TIMESTAMP '{forward} 03:00:00' THEN 'nonexistent'
    WHEN x >= TIMESTAMP '{back} 01:00:00'    AND x < TIMESTAMP '{back} 02:00:00'    THEN 'ambiguous'
    ELSE 'unique' END",
  year = yr, next_year = next_yr, forward = clocks[['forward']], back = clocks[['back']])
run(con, "
  CREATE MACRO utc_seconds(x) AS CASE WHEN time_status(x) = 'unique' THEN
    epoch(x) + 3600 * CASE WHEN x >= TIMESTAMP '{forward} 03:00:00' AND x < TIMESTAMP '{back} 01:00:00' THEN 4 ELSE 5 END
  END",
  forward = clocks[['forward']], back = clocks[['back']])

# Check a. Every half-hour of the year (00:30, 01:30, ...). Times travel to R as text, so no time zone is implied.
grid <- query(con, "
  SELECT strftime(t, '%Y-%m-%d %H:%M:%S') AS local_time, time_status(t) AS status, utc_seconds(t) AS utc_s
  FROM generate_series(TIMESTAMP '{year}-01-01 00:30:00', TIMESTAMP '{next_year}-01-01 23:30:00', INTERVAL 1 HOUR) AS g(t)",
  year = yr, next_year = next_yr)
not_unique <- grid[status != 'unique']
stopifnot(
  grid[status == 'unique', all(utc_s == utc(local_time))],
  nrow(not_unique) == 2L,
  not_unique[status == 'nonexistent', local_time] == paste(clocks[['forward']], '02:30:00'),
  not_unique[status == 'ambiguous',   local_time] == paste(clocks[['back']],    '01:30:00'),
  all(is.na(not_unique$utc_s)))
say(yr, 'time rule equals the time-zone database at', nrow(grid) - 2L, 'half-hours; 2 have no UTC instant')

# ---- 2. one text file out of the zip --------------------------------------------------------------------------
# The outer zip has an overflowed directory that only 7-Zip reads.
seven_zip <- function(...) stopifnot(system2('7z', c(...), stdout = FALSE) == 0)
extract <- function(month, kind) {
  member <- sprintf('FOIL%s/trip_%s_%d.zip', yr, kind, month)
  inner  <- file.path(work, member)
  out    <- file.path(work, sprintf('m%02d_%s', month, kind))
  unlink(out, recursive = TRUE)
  seven_zip('x', '-y', paste0('-o', work), shQuote(zip_file), member)
  seven_zip('x', '-y', paste0('-o', out), shQuote(inner))
  unlink(inner)
  csv <- list.files(out, pattern = '\\.csv$', full.names = TRUE, recursive = TRUE)
  stopifnot(length(csv) == 1L)
  csv
}
lines_with_text <- function(csv) as.numeric(system2('grep', c('-c', "'[^[:space:]]'", shQuote(csv)), stdout = TRUE))
line_at <- function(csv, n) system2('sed', c('-n', sprintf("'%.0fp;%.0fq'", n, n), shQuote(csv)), stdout = TRUE)

# ---- 3. one month ---------------------------------------------------------------------------------------------
KEY  <- c('medallion', 'hack_license', 'vendor_id', 'pickup_datetime')
TRIMMED_KEYS <- paste(sprintf("nullif(trim(%s), '') AS %s", KEY, KEY), collapse = ', ')   # a blank field is a missing field
TRIP_NUMBERS <- c('rate_code', 'passenger_count', 'trip_time_in_secs', 'trip_distance',
                  'pickup_longitude', 'pickup_latitude', 'dropoff_longitude', 'dropoff_latitude')
FARE_NUMBERS <- c('fare_amount', 'surcharge', 'mta_tax', 'tip_amount', 'tolls_amount', 'total_amount')
as_numbers <- function(alias, fields) paste(sprintf('try_cast(%s.%s AS DOUBLE) AS %s', alias, fields, fields), collapse = ', ')

# Read one text file into table `kind`, every field as text, with source_row = its position in the file.
read_file <- function(month, kind) {
  csv <- extract(month, kind)
  run(con, "
    CREATE OR REPLACE TABLE {kind} AS
    SELECT ordinality AS source_row, * EXCLUDE (ordinality) REPLACE ({trimmed_keys})
    FROM read_csv('{csv}', header = true, all_varchar = true, normalize_names = true, strict_mode = true) WITH ORDINALITY",
    kind = kind, trimmed_keys = TRIMMED_KEYS, csv = csv)
  rows <- query(con, 'SELECT count(*) AS n FROM {kind}', kind = kind)$n
  stopifnot(rows == lines_with_text(csv) - 1)                                    # check b (one line is the header)
  for (r in unique(c(1, rows %/% 2, rows))) {                                    # check c
    record <- query(con, 'SELECT medallion, hack_license, pickup_datetime FROM {kind} WHERE source_row = {r}', kind = kind, r = r)
    line   <- line_at(csv, r + 1)
    stopifnot(nrow(record) == 1L, all(vapply(na.omit(unlist(record)), grepl, logical(1), x = line, fixed = TRUE)))
  }
  unlink(dirname(csv), recursive = TRUE)
  rows
}

import_month <- function(month) {
  trip_rows <- read_file(month, 'data')
  fare_rows <- read_file(month, 'fare')

  # Rule 1: row r of one file is row r of the other
  differs    <- paste(sprintf('t.%s IS DISTINCT FROM f.%s', KEY, KEY), collapse = ' OR ')
  misaligned <- query(con, 'SELECT count(*) AS n FROM data t JOIN fare f USING (source_row) WHERE {differs}', differs = differs)$n
  stopifnot(trip_rows == fare_rows, misaligned == 0)
  repeated_keys <- query(con, 'SELECT count(*) AS n FROM (SELECT {keys} FROM data GROUP BY ALL HAVING count(*) > 1)',
                         keys = paste(KEY, collapse = ', '))$n               # for the record: why the key alone will not do

  # Rule 2: times
  run(con, "
    CREATE OR REPLACE TABLE joined AS
    WITH paired AS (
      SELECT {month}::UTINYINT AS source_month, t.source_row,
             '{year}:' || t.hack_license AS driver_id,
             '{year}:' || t.medallion    AS vehicle_id,
             t.vendor_id,
             try_strptime(t.pickup_datetime,  '%Y-%m-%d %H:%M:%S') AS pickup_local,
             try_strptime(t.dropoff_datetime, '%Y-%m-%d %H:%M:%S') AS dropoff_local,
             upper(trim(f.payment_type)) AS payment_type,
             {trip_numbers},
             {fare_numbers}
      FROM data t JOIN fare f USING (source_row))
    SELECT *,
           time_status(pickup_local)  AS pickup_time_status,
           time_status(dropoff_local) AS dropoff_time_status,
           utc_seconds(pickup_local)  AS pickup_utc_s,
           utc_seconds(dropoff_local) AS dropoff_utc_s,
           hash(driver_id) % {buckets} AS driver_bucket
    FROM paired",
    month = month, year = yr, trip_numbers = as_numbers('t', TRIP_NUMBERS), fare_numbers = as_numbers('f', FARE_NUMBERS),
    buckets = STAGING_BUCKETS)

  described <- query(con, "
    SELECT count(*)                                   AS joined_rows,
           count(DISTINCT source_row)                 AS distinct_rows,
           count(*) FILTER (WHERE driver_id IS NULL)  AS no_driver,
           count(*) FILTER (WHERE vehicle_id IS NULL) AS no_vehicle,
           count(*) FILTER (WHERE pickup_time_status = 'unparsed' OR dropoff_time_status = 'unparsed')         AS time_unparsed,
           count(*) FILTER (WHERE pickup_time_status = 'out_of_range' OR dropoff_time_status = 'out_of_range') AS time_out_of_range,
           count(*) FILTER (WHERE pickup_time_status IN ('nonexistent', 'ambiguous')
                               OR dropoff_time_status IN ('nonexistent', 'ambiguous'))                         AS time_in_clock_change
    FROM joined")
  stopifnot(described$joined_rows == trip_rows, described$distinct_rows == trip_rows)   # each record exactly once

  dest <- file.path(staging, sprintf('month=%02d', month))
  unlink(dest, recursive = TRUE)
  run(con, "COPY joined TO '{dest}' (FORMAT PARQUET, COMPRESSION ZSTD, PARTITION_BY (driver_bucket))", dest = dest)
  for (table in c('data', 'fare', 'joined')) run(con, 'DROP TABLE {table}', table = table)
  run(con, 'CHECKPOINT')

  cbind(month = month, trip_rows = trip_rows, fare_rows = fare_rows, repeated_keys = repeated_keys, described[, !'distinct_rows'])
}

# ---- 4. the months; a month is recorded only when its files are complete, so an interrupted run resumes --------
counts_file <- year_dir(yr, 'import_counts.csv')
counts <- if (file.exists(counts_file)) fread(counts_file) else NULL
for (m in setdiff(months, counts$month)) {
  counts <- rbind(counts, import_month(m))
  fwrite(counts, counts_file)
  say(yr, 'month', m, 'trips', counts[month == m, trip_rows])
}
dbDisconnect(con, shutdown = TRUE)
unlink(work, recursive = TRUE)
say(if (setequal(counts$month, 1:12)) 'IMPORT_COMPLETE' else 'MONTHS_IMPORTED', yr, 'trips', counts[, sum(trip_rows)])
