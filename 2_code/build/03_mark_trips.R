# 03_mark_trips.R — say, for every trip, whether its time, place and amounts were recorded, and name the next trip.
#   Rscript 2_code/build/03_mark_trips.R 2011
#
# In : <DATA>/<year>/driver_trips/   every driver's trips in order (step 2)
# Out: <DATA>/<year>/trips/          the same rows in the same order, with
#        a zero that the source wrote where it had no value turned into a missing value
#          (coordinates, distance, meter time, passenger count), and four new columns:
#        time_ok       both times are a unique moment and the drop-off is after the pickup
#        place_ok      pickup and drop-off coordinates were both recorded
#        amounts_ok    the trip was paid in cash or by card (not a no-charge, disputed or unknown payment)
#        next_trip_id  the trip_id of the same driver's next trip; missing on the driver's last trip of the year
# This step asks only whether a value was recorded, not whether it is plausible. No row is dropped.
source('2_code/config.R')
yr    <- year_arg()
trips <- year_dir(yr, 'driver_trips')
out   <- year_dir(yr, 'trips')
unlink(out, recursive = TRUE)
dir.create(out)
con <- open_db()

mark_group <- function(group) {
  name <- sprintf('group_%02d.parquet', group)
  file <- file.path(out, name)
  run(con, "
    COPY (
      WITH recorded AS (
        SELECT * REPLACE (
                 CASE WHEN pickup_longitude  <> 0 AND pickup_latitude  <> 0 THEN pickup_longitude  END AS pickup_longitude,
                 CASE WHEN pickup_longitude  <> 0 AND pickup_latitude  <> 0 THEN pickup_latitude   END AS pickup_latitude,
                 CASE WHEN dropoff_longitude <> 0 AND dropoff_latitude <> 0 THEN dropoff_longitude END AS dropoff_longitude,
                 CASE WHEN dropoff_longitude <> 0 AND dropoff_latitude <> 0 THEN dropoff_latitude  END AS dropoff_latitude,
                 nullif(trip_distance, 0)     AS trip_distance,
                 nullif(trip_time_in_secs, 0) AS trip_time_in_secs,
                 nullif(passenger_count, 0)   AS passenger_count)
        FROM read_parquet('{trips}/{name}'))
      SELECT *,
             coalesce(dropoff_utc_s > pickup_utc_s, false)                     AS time_ok,
             pickup_longitude IS NOT NULL AND dropoff_longitude IS NOT NULL    AS place_ok,
             payment_type IN ('CSH', 'CRD')                                    AS amounts_ok,
             lead(trip_id) OVER (PARTITION BY driver_id ORDER BY trip_number)  AS next_trip_id
      FROM recorded
      ORDER BY driver_id, trip_number)
    TO '{file}' (FORMAT PARQUET, COMPRESSION ZSTD)",
    trips = trips, name = name, file = file)

  query(con, "
    SELECT count(*)                                                 AS trips,
           count(*) FILTER (WHERE next_trip_id IS NULL)             AS last_trips,
           count(*) FILTER (WHERE NOT time_ok)                      AS time_not_ok,
           count(*) FILTER (WHERE pickup_utc_s IS NULL OR dropoff_utc_s IS NULL) AS time_not_unique,
           count(*) FILTER (WHERE dropoff_utc_s <= pickup_utc_s)    AS dropoff_not_after_pickup,
           count(*) FILTER (WHERE NOT place_ok)                     AS place_not_ok,
           count(*) FILTER (WHERE pickup_longitude IS NULL)         AS pickup_place_missing,
           count(*) FILTER (WHERE dropoff_longitude IS NULL)        AS dropoff_place_missing,
           count(*) FILTER (WHERE NOT amounts_ok)                   AS amounts_not_ok,
           count(*) FILTER (WHERE trip_distance IS NULL)            AS distance_missing,
           count(*) FILTER (WHERE trip_time_in_secs IS NULL)        AS meter_time_missing,
           count(*) FILTER (WHERE passenger_count IS NULL)          AS passengers_missing
    FROM read_parquet('{file}')", file = file)
}

counts <- rbindlist(lapply(seq_len(STAGING_BUCKETS) - 1L, mark_group))[, lapply(.SD, sum)]
dbDisconnect(con, shutdown = TRUE)

# Checks: no row was lost, every driver has exactly one last trip, and the two reasons for a bad time do not overlap.
before <- fread(year_dir(yr, 'driver_trips_counts.csv'))
stopifnot(counts$trips == before$trips,
          counts$last_trips == before$drivers,
          counts$time_not_ok == counts$time_not_unique + counts$dropoff_not_after_pickup)
fwrite(counts, year_dir(yr, 'trips_counts.csv'))
say('TRIPS_COMPLETE', yr, 'trips', counts$trips, 'time not ok', counts$time_not_ok,
    'place not ok', counts$place_not_ok, 'amounts not ok', counts$amounts_not_ok)
