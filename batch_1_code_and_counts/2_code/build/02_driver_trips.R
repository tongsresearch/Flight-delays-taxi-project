# 02_driver_trips.R — put every driver's trips in order of pickup time and number them.
#   Rscript 2_code/build/02_driver_trips.R 2011
#
# In : <DATA>/<year>/staging/        the imported records (step 1), one row per trip, in file order
# Out: <DATA>/<year>/driver_trips/   the same rows, sorted by driver and pickup time, with three new columns:
#        trip_id           year-month-row of the original record, e.g. 2011-03-00000512
#        trip_number       1, 2, 3, ... within the driver's year
#        same_pickup_time  TRUE if the driver has another trip with exactly the same pickup time
# No row is dropped and no row is changed.
source('2_code/config.R')
yr      <- year_arg()
staging <- year_dir(yr, 'staging')
out     <- year_dir(yr, 'driver_trips')
unlink(out, recursive = TRUE)
dir.create(out)
con <- open_db()

# One group of drivers at a time, so that a year never has to fit in memory at once.
order_group <- function(group) {
  file <- file.path(out, sprintf('group_%02d.parquet', group))
  run(con, "
    COPY (
      SELECT printf('{year}-%02d-%08d', source_month, source_row)     AS trip_id,
             row_number() OVER in_order                               AS trip_number,
             count(*) OVER (PARTITION BY driver_id, pickup_local) > 1 AS same_pickup_time,
             *
      FROM read_parquet('{staging}/month=*/driver_bucket={group}/*.parquet', hive_partitioning = false)
      WINDOW in_order AS (PARTITION BY driver_id ORDER BY pickup_local, source_month, source_row)
      ORDER BY driver_id, trip_number)
    TO '{file}' (FORMAT PARQUET, COMPRESSION ZSTD)",
    year = yr, staging = staging, group = group, file = file)

  query(con, "
    SELECT count(*)                                 AS trips,
           count(DISTINCT trip_id)                  AS trip_ids,
           count(DISTINCT driver_id)                AS drivers,
           count(*) FILTER (WHERE trip_number = 1)  AS first_trips,
           count(*) FILTER (WHERE same_pickup_time) AS same_pickup_time
    FROM read_parquet('{file}')", file = file)
}

counts <- rbindlist(lapply(seq_len(STAGING_BUCKETS) - 1L, order_group))
dbDisconnect(con, shutdown = TRUE)

# Checks: every imported record is here once, and every driver's numbering starts at 1 exactly once.
imported <- fread(year_dir(yr, 'import_counts.csv'))[, sum(trip_rows)]
stopifnot(sum(counts$trips) == imported,
          counts$trip_ids == counts$trips,
          counts$first_trips == counts$drivers)
fwrite(counts[, lapply(.SD, sum)], year_dir(yr, 'driver_trips_counts.csv'))
say('DRIVER_TRIPS_COMPLETE', yr, 'trips', sum(counts$trips), 'drivers', sum(counts$drivers),
    'same pickup time', sum(counts$same_pickup_time))
