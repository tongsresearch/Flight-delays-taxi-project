# 08_events.R — every drop-off at JFK or LaGuardia, and what its driver did in the twelve hours after.
#   Rscript 2_code/build/08_events.R 2011
#
# In : <DATA>/<year>/trip_table/   the finished trip table (step 6)
# Out: <DATA>/<year>/events/       one row per event:
#   event_id          the trip_id of the trip that ends at the airport
#   driver_id, airport, dropoff_utc_s, dropoff_local
#   origin, inbound_minutes, inbound_miles     the trip into the airport: pickup place, duration, distance
#   next_trip_id, minutes_to_next, next_pickup_place, next_ok     the driver's next record and whether it is trip_ok
#   place_60, place_120, place_720    where the next pickup is within 60, 120, 720 minutes:
#                                     same | manhattan | other_airport | elsewhere | unlocated | none
#   wait_minutes      minutes to the next pickup; 720 if there is none within twelve hours (a lower bound);
#                     missing if the next record cannot be located
#   receipts_1 .. receipts_12   fare + tip of the trips that START within h hours of the drop-off, in dollars;
#                     0 if there is none; missing if one of them cannot be counted
#   receipts_2_same, receipts_2_outside   receipts_2 split by where the trip was picked up: at the airport of the
#                     drop-off, or anywhere else. The two add up to receipts_2
#   pickups_2, occupied_2       number of those trips, and minutes with a passenger, in the first two hours
#   trips_12, not_countable_12  records that start within twelve hours, and those among them that cannot be counted
#
# Which drop-offs are events (rules C1 to C4): the place is JFK or LGA; the trip is trip_ok; the twelve hours after
# the drop-off are inside the year; and they do not contain the hour repeated when the clocks go back.
# Which trips can be counted in receipts (rule F5): receipts_ok and trip_ok, except that a missing distance alone
# does not prevent counting, because the distance is not needed to know what the trip earned.
source('2_code/config.R')
yr    <- year_arg()
table <- year_dir(yr, 'trip_table')
out   <- year_dir(yr, 'events')
unlink(out, recursive = TRUE)
dir.create(out)
con <- open_db()

WINDOW   <- 12 * HOUR
YEAR_END <- utc(sprintf('%d-01-01 00:00:00', as.integer(yr) + 1L))
# The repeated hour: on the day the clocks go back, 01:00 to 02:00 happens twice, which is two real hours.
REPEATED_START <- utc(paste(CLOCK_CHANGE[[yr]]['back'], '00:00:00')) + HOUR
REPEATED_END   <- REPEATED_START + 2 * HOUR

IS_EVENT <- fill("
  trip_ok AND dropoff_place IN ('JFK', 'LGA')
  AND dropoff_utc_s + {window} <= {year_end}
  AND NOT (dropoff_utc_s < {repeated_end} AND dropoff_utc_s + {window} > {repeated_start})",
  window = WINDOW, year_end = YEAR_END, repeated_start = REPEATED_START, repeated_end = REPEATED_END)

COUNTABLE <- "
  receipts_ok AND time_ok AND place_ok AND pickup_place IS NOT NULL AND dropoff_place IS NOT NULL AND sequence_ok
  AND NOT (too_short OR too_long OR too_fast OR meter_mismatch OR route_implausible OR too_far)"

# Where the next pickup is within `minutes` of the drop-off (rules D3, D4). Exactly one of six values.
place_within <- function(minutes) sprintf("
  CASE WHEN next_trip_id IS NULL                              THEN 'none'           -- the driver's last record of the year
       WHEN minutes_to_next IS NULL OR minutes_to_next < 0    THEN 'unlocated'      -- the gap is not known
       WHEN minutes_to_next > %d                              THEN 'none'           -- the next record is later than this
       WHEN NOT next_ok                                       THEN 'unlocated'      -- a record, but not a usable trip
       WHEN next_pickup_place = airport                       THEN 'same'
       WHEN next_pickup_place = 'MAN'                         THEN 'manhattan'
       WHEN next_pickup_place IN ('JFK', 'LGA') AND minutes_to_next < 5 THEN 'unlocated'   -- the other airport in under 5 minutes
       WHEN next_pickup_place IN ('JFK', 'LGA')               THEN 'other_airport'
       ELSE 'elsewhere' END AS place_%d", minutes, minutes)

# Receipts within h hours (rules F2 to F5): missing if a trip that starts in those hours cannot be counted.
receipts_within <- function(h) sprintf("
  CASE WHEN count(*) FILTER (WHERE NOT r.countable AND r.pickup_utc_s <= e.dropoff_utc_s + %d) = 0
       THEN coalesce(sum(r.receipts) FILTER (WHERE r.pickup_utc_s <= e.dropoff_utc_s + %d), 0) END AS receipts_%d",
  h * HOUR, h * HOUR, h)

build_group <- function(group) {
  name <- sprintf('group_%02d.parquet', group)
  file <- file.path(out, name)
  run(con, "
    COPY (
      WITH trips AS (
        SELECT *, lead(trip_ok) OVER (PARTITION BY driver_id ORDER BY trip_number) AS next_ok,
               {countable}              AS countable,
               fare_amount + tip_amount AS receipts
        FROM read_parquet('{table}/{name}')),
      events AS (
        SELECT trip_id AS event_id, driver_id, dropoff_place AS airport, dropoff_utc_s, dropoff_local,
               pickup_place AS origin, (dropoff_utc_s - pickup_utc_s) / 60 AS inbound_minutes, trip_distance AS inbound_miles,
               next_trip_id, minutes_to_next, next_pickup_place, next_ok
        FROM trips
        WHERE {is_event}),
      placed AS (
        SELECT *, {place_60}, {place_120}, {place_720}
        FROM events),
      followed AS (
        SELECT e.event_id,
               {receipts},
               count(r.trip_id)                                                                 AS trips_12,
               count(*) FILTER (WHERE NOT r.countable)                                          AS not_countable_12,
               count(*) FILTER (WHERE NOT r.countable AND r.pickup_utc_s <= e.dropoff_utc_s + {two_hours}) AS not_countable_2,
               coalesce(sum(r.receipts) FILTER (WHERE r.pickup_utc_s <= e.dropoff_utc_s + {two_hours}
                                                  AND r.pickup_place = e.airport), 0)            AS receipts_2_same,
               coalesce(sum(r.receipts) FILTER (WHERE r.pickup_utc_s <= e.dropoff_utc_s + {two_hours}
                                                  AND r.pickup_place <> e.airport), 0)           AS receipts_2_outside,
               count(r.trip_id) FILTER (WHERE r.pickup_utc_s <= e.dropoff_utc_s + {two_hours})  AS pickups_2,
               coalesce(sum(least(r.dropoff_utc_s, e.dropoff_utc_s + {two_hours}) - r.pickup_utc_s)
                          FILTER (WHERE r.pickup_utc_s <= e.dropoff_utc_s + {two_hours}), 0) / 60 AS occupied_2
        FROM events e
        LEFT JOIN trips r ON r.driver_id = e.driver_id
                         AND r.pickup_utc_s >= e.dropoff_utc_s AND r.pickup_utc_s <= e.dropoff_utc_s + {window}
        GROUP BY e.event_id, e.airport)
      SELECT p.*,
             CASE p.place_720 WHEN 'none' THEN 720 WHEN 'unlocated' THEN NULL ELSE p.minutes_to_next END AS wait_minutes,
             {receipt_columns},
             CASE WHEN f.not_countable_2 = 0 THEN f.receipts_2_same    END AS receipts_2_same,
             CASE WHEN f.not_countable_2 = 0 THEN f.receipts_2_outside END AS receipts_2_outside,
             CASE WHEN f.not_countable_2 = 0 THEN f.pickups_2  END AS pickups_2,
             CASE WHEN f.not_countable_2 = 0 THEN f.occupied_2 END AS occupied_2,
             f.trips_12, f.not_countable_12
      FROM placed p JOIN followed f USING (event_id)
      ORDER BY p.driver_id, p.dropoff_utc_s)
    TO '{file}' (FORMAT PARQUET, COMPRESSION ZSTD)",
    table = table, name = name, file = file, countable = COUNTABLE, is_event = IS_EVENT,
    place_60 = place_within(60), place_120 = place_within(120), place_720 = place_within(720),
    receipts = paste(vapply(1:12, receipts_within, character(1)), collapse = ','),
    receipt_columns = paste0('f.receipts_', 1:12, collapse = ', '),
    two_hours = 2 * HOUR, window = WINDOW)

  query(con, "
    SELECT (SELECT count(*) FROM read_parquet('{table}/{name}') WHERE {is_event}) AS eligible,
           count(*) AS events, count(DISTINCT event_id) AS event_ids,
           count(*) FILTER (WHERE airport = 'JFK')           AS jfk,
           count(*) FILTER (WHERE place_60 = 'unlocated')    AS unlocated_60,
           count(*) FILTER (WHERE wait_minutes IS NULL)      AS wait_missing,
           count(*) FILTER (WHERE receipts_2  IS NOT NULL)   AS receipts_2_complete,
           count(*) FILTER (WHERE receipts_12 IS NOT NULL)   AS receipts_12_complete,
           count(*) FILTER (WHERE (receipts_12 IS NULL) <> (not_countable_12 > 0)) AS receipts_rule_broken,
           count(*) FILTER (WHERE receipts_12 < receipts_2)  AS receipts_not_cumulative,
           count(*) FILTER (WHERE abs(receipts_2_same + receipts_2_outside - receipts_2) > 1e-6) AS receipts_split_broken
    FROM read_parquet('{file}')", table = table, name = name, file = file, is_event = IS_EVENT)
}

counts <- rbindlist(lapply(seq_len(STAGING_BUCKETS) - 1L, build_group))[, lapply(.SD, sum)]
dbDisconnect(con, shutdown = TRUE)

# Checks: every eligible drop-off is exactly one event; receipts are missing exactly when a trip cannot be counted;
# receipts over twelve hours are never below receipts over two; the two places add up to two-hour receipts.
stopifnot(counts$events == counts$eligible,
          counts$event_ids == counts$events,
          counts$receipts_rule_broken == 0,
          counts$receipts_not_cumulative == 0,
          counts$receipts_split_broken == 0)
fwrite(counts, year_dir(yr, 'events_counts.csv'))
say('EVENTS_COMPLETE', yr, 'events', counts$events, 'JFK', counts$jfk,
    'receipts complete for twelve hours', counts$receipts_12_complete)
