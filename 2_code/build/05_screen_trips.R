# 05_screen_trips.R — is each trip, taken by itself, physically believable?
#   Rscript 2_code/build/05_screen_trips.R 2011
#
# In : <DATA>/<year>/linked_trips/     every trip with its place and its link to the next trip (step 4)
# Out: <DATA>/<year>/screened_trips/   the same rows in the same order, with one column per reason (TRUE = fails):
#        too_short          under 10 seconds, or under a minute with a fare above $10
#        too_long           over three hours
#        too_fast           the recorded distance implies more than 80 miles per hour
#        meter_mismatch     the meter's own duration differs from drop-off minus pickup by more than a minute
#        route_implausible  a trip between JFK and Manhattan under 5 minutes or under 10 miles, or a trip between
#                           an airport and Manhattan whose recorded distance is clearly shorter than the straight line
#        too_far            the recorded distance is over 100 miles
#        no_distance        the distance was not recorded
#      and
#        trip_ok            time_ok, place_ok, both places known, sequence_ok, and none of the seven reasons
# A reason that cannot be evaluated (a time or a distance is missing) does not apply. No row is dropped.
source('2_code/config.R')
yr     <- year_arg()
linked <- year_dir(yr, 'linked_trips')
out    <- year_dir(yr, 'screened_trips')
unlink(out, recursive = TRUE)
dir.create(out)
con <- open_db()

REASONS <- c('too_short', 'too_long', 'too_fast', 'meter_mismatch', 'route_implausible', 'too_far', 'no_distance')

screen_group <- function(group) {
  name <- sprintf('group_%02d.parquet', group)
  file <- file.path(out, name)
  run(con, "
    COPY (
      WITH measured AS (
        SELECT *,
               CASE WHEN time_ok THEN dropoff_utc_s - pickup_utc_s END AS seconds,
               3958.76 * 2 * asin(least(1, sqrt(
                 pow(sin(radians(dropoff_latitude - pickup_latitude) / 2), 2) +
                 cos(radians(pickup_latitude)) * cos(radians(dropoff_latitude)) *
                 pow(sin(radians(dropoff_longitude - pickup_longitude) / 2), 2)))) AS straight_miles,
               (pickup_place = 'JFK' AND dropoff_place = 'MAN') OR (pickup_place = 'MAN' AND dropoff_place = 'JFK') AS jfk_manhattan,
               (pickup_place = 'LGA' AND dropoff_place = 'MAN') OR (pickup_place = 'MAN' AND dropoff_place = 'LGA') AS lga_manhattan
        FROM read_parquet('{linked}/{name}')),
      screened AS (
        SELECT * EXCLUDE (seconds, straight_miles, jfk_manhattan, lga_manhattan),
               coalesce(seconds < 10 OR (seconds < 60 AND fare_amount > 10), false)   AS too_short,
               coalesce(seconds > 3 * {hour}, false)                                  AS too_long,
               coalesce(trip_distance * {hour} / seconds > 80, false)                 AS too_fast,
               coalesce(abs(trip_time_in_secs - seconds) > 60, false)                 AS meter_mismatch,
               coalesce((jfk_manhattan AND (seconds < 300 OR trip_distance < 10)) OR
                        ((jfk_manhattan OR lga_manhattan) AND trip_distance + 0.5 < 0.8 * straight_miles), false) AS route_implausible,
               coalesce(trip_distance > 100, false)                                   AS too_far,
               trip_distance IS NULL                                                  AS no_distance
        FROM measured)
      SELECT *,
             time_ok AND place_ok AND pickup_place IS NOT NULL AND dropoff_place IS NOT NULL AND sequence_ok
               AND NOT ({any_reason}) AS trip_ok
      FROM screened
      ORDER BY driver_id, trip_number)
    TO '{file}' (FORMAT PARQUET, COMPRESSION ZSTD)",
    linked = linked, name = name, file = file, hour = HOUR, any_reason = paste(REASONS, collapse = ' OR '))

  query(con, "
    SELECT count(*) AS trips, {reason_counts},
           count(*) FILTER (WHERE trip_ok)                                    AS trip_ok,
           count(*) FILTER (WHERE dropoff_place IN ('JFK', 'LGA'))             AS airport_dropoffs,
           count(*) FILTER (WHERE dropoff_place IN ('JFK', 'LGA') AND trip_ok) AS airport_dropoffs_ok
    FROM read_parquet('{file}')",
    file = file, reason_counts = paste(sprintf('count(*) FILTER (WHERE %s) AS %s', REASONS, REASONS), collapse = ', '))
}

counts <- rbindlist(lapply(seq_len(STAGING_BUCKETS) - 1L, screen_group))[, lapply(.SD, sum)]
dbDisconnect(con, shutdown = TRUE)

# Checks: no row was lost, and the distance that is missing here is the distance that was missing in step 3.
before <- fread(year_dir(yr, 'trips_counts.csv'))
stopifnot(counts$trips == before$trips,
          counts$no_distance == before$distance_missing)
fwrite(counts, year_dir(yr, 'screened_trips_counts.csv'))
say('SCREENED_TRIPS_COMPLETE', yr, 'trips', counts$trips, 'trip ok', counts$trip_ok,
    'airport drop-offs ok', counts$airport_dropoffs_ok)
