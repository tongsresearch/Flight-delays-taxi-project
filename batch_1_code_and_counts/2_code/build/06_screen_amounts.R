# 06_screen_amounts.R — can the fare and tip of each trip be used as receipts? The last step of the trip table.
#   Rscript 2_code/build/06_screen_amounts.R 2011
#
# In : <DATA>/<year>/screened_trips/   every trip, screened as a trip (step 5)
# Out: <DATA>/<year>/trip_table/       the same rows in the same order, with
#        amounts_inconsistent  fare, tip, surcharge, tax or tolls is negative, the fare is not positive,
#                              or the parts do not add up to the total (5 cents allowed)
#        fare_off_tariff       the fare is not possible under the tariff of its rate code (see TARIFF below)
#        receipts_ok           amounts_ok (paid in cash or by card) and neither of the two reasons above
# receipts_ok is separate from trip_ok: a trip with unusable amounts still shows where the driver went and when.
# A reason that cannot be evaluated (a time or a distance is missing) does not apply. No row is dropped.
source('2_code/config.R')
yr       <- year_arg()
screened <- year_dir(yr, 'screened_trips')
out      <- year_dir(yr, 'trip_table')
unlink(out, recursive = TRUE)
dir.create(out)
con <- open_db()

# The tariff. Until the fare rise: $2.50 initial charge, $2.00 a mile, $0.40 a minute, JFK flat fare $45, Newark
# surcharge $15. From the fare rise: $2.50 a mile, $0.50 a minute, JFK flat fare $52, Newark surcharge $17.50.
# Meters were recalibrated over several weeks, so from the rise on a JFK flat fare of either $45 or $52 is accepted.
# A metered fare may exceed "initial charge + every mile + every minute" by at most $2.
TARIFF <- "
  CASE rate_code
    WHEN 1 THEN fare_amount < 2.1  OR fare_amount > 2.5 + per_mile * trip_distance + per_minute * minutes + 2            -- standard rate
    WHEN 2 THEN abs(fare_amount - 45) > 1 AND (NOT after_rise OR abs(fare_amount - 52) > 1)                              -- JFK flat fare
    WHEN 3 THEN fare_amount < 17.1 OR fare_amount > newark_base + per_mile * trip_distance + per_minute * minutes + 2    -- Newark
    WHEN 4 THEN fare_amount < 2.1  OR fare_amount > 2.5 + 2 * per_mile * trip_distance + 2 * per_minute * minutes + 2    -- out of town: double rate
    ELSE false                                                                                                           -- negotiated and other fares: no rule
  END"

screen_group <- function(group) {
  name <- sprintf('group_%02d.parquet', group)
  file <- file.path(out, name)
  run(con, "
    COPY (
      WITH priced AS (
        SELECT *,
               CASE WHEN time_ok THEN (dropoff_utc_s - pickup_utc_s) / 60 END AS minutes,
               pickup_utc_s >= {fare_rise}                                    AS after_rise,
               CASE WHEN pickup_utc_s >= {fare_rise} THEN 2.5 ELSE 2.0  END   AS per_mile,
               CASE WHEN pickup_utc_s >= {fare_rise} THEN 0.5 ELSE 0.4  END   AS per_minute,
               CASE WHEN pickup_utc_s >= {fare_rise} THEN 20  ELSE 17.5 END   AS newark_base
        FROM read_parquet('{screened}/{name}')),
      checked AS (
        SELECT * EXCLUDE (minutes, after_rise, per_mile, per_minute, newark_base),
               NOT coalesce(fare_amount > 0 AND tip_amount >= 0 AND surcharge >= 0 AND mta_tax >= 0 AND tolls_amount >= 0 AND
                            abs(total_amount - fare_amount - tip_amount - surcharge - mta_tax - tolls_amount) <= 0.05,
                            false)          AS amounts_inconsistent,
               coalesce({tariff}, false)    AS fare_off_tariff
        FROM priced)
      SELECT *, amounts_ok AND NOT amounts_inconsistent AND NOT fare_off_tariff AS receipts_ok
      FROM checked
      ORDER BY driver_id, trip_number)
    TO '{file}' (FORMAT PARQUET, COMPRESSION ZSTD)",
    screened = screened, name = name, file = file, fare_rise = utc(FARE_RISE), tariff = TARIFF)

  query(con, "
    SELECT count(*)                                                     AS trips,
           count(*) FILTER (WHERE NOT amounts_ok)                       AS payment_not_cash_or_card,
           count(*) FILTER (WHERE amounts_inconsistent)                 AS amounts_inconsistent,
           count(*) FILTER (WHERE fare_off_tariff)                      AS fare_off_tariff,
           count(*) FILTER (WHERE receipts_ok)                          AS receipts_ok,
           count(*) FILTER (WHERE trip_ok)                              AS trip_ok,
           count(*) FILTER (WHERE trip_ok AND receipts_ok)              AS trip_and_receipts_ok,
           count(*) FILTER (WHERE trip_ok AND dropoff_place IN ('JFK', 'LGA'))                 AS airport_dropoffs_ok,
           count(*) FILTER (WHERE trip_ok AND receipts_ok AND dropoff_place IN ('JFK', 'LGA')) AS airport_dropoffs_receipts_ok
    FROM read_parquet('{file}')", file = file)
}

counts <- rbindlist(lapply(seq_len(STAGING_BUCKETS) - 1L, screen_group))[, lapply(.SD, sum)]
dbDisconnect(con, shutdown = TRUE)

# Checks: no row was lost, and the earlier marks arrive unchanged.
before <- fread(year_dir(yr, 'screened_trips_counts.csv'))
stopifnot(counts$trips == before$trips,
          counts$trip_ok == before$trip_ok,
          counts$payment_not_cash_or_card == fread(year_dir(yr, 'trips_counts.csv'))$amounts_not_ok)
fwrite(counts, year_dir(yr, 'trip_table_counts.csv'))
say('TRIP_TABLE_COMPLETE', yr, 'trips', counts$trips, 'trip ok', counts$trip_ok,
    'trip and receipts ok', counts$trip_and_receipts_ok)
