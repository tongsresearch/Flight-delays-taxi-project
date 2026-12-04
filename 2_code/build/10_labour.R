# 10_labour.R — what the driver did in hours 2 to 12 after the drop-off: shifts, pickups, working time, speed, tips.
#   Rscript 2_code/build/10_labour.R 2011
#
# In : <DATA>/<year>/trip_table/, <DATA>/<year>/events/, <PANELS>/event_panel_<year>.rds
# Out: <PANELS>/labour_<year>.rds   one row per event of the earnings cohort:
#   event_id
#   remaining_shift   minutes from the drop-off to the end of the shift it belongs to, at most 720
#   ends_4h, ends_8h  0 or 100: the shift ends within 4, within 8 hours of the drop-off
#   pickups_late      trips that start in hours 2 to 12
#   work_minutes      minutes of the driver's shifts that fall in hours 2 to 12
#   occupied_minutes, vacant_minutes   that time with and without a passenger (they add up to work_minutes)
#   pickups_per_hour  pickups_late per hour of work_minutes; missing if the driver did not work in hours 2 to 12
#   speed             miles per hour with a passenger over the trips that start in hours 2 to 12 and have a known
#                     distance; missing if there is none
#   tip_rate          tips as a percentage of fares on the card trips that start within 12 hours; missing if none
#
# Shift (rule L1): a run of the driver's records with less than six hours between a pickup and the latest earlier
# drop-off. Shifts are built from every record whose times are usable (time_ok) and that lasts at most six hours.
# Cohort (rule L2): the earnings cohort only. There every record of the twelve hours can be counted, so none of
# these outcomes rests on a record with unusable times or amounts.
source('2_code/config.R')
yr     <- year_arg()
table  <- year_dir(yr, 'trip_table')
events <- year_dir(yr, 'events')
con    <- open_db()

SHIFT_BREAK <- 6 * HOUR
EARLY       <- 2 * HOUR
WINDOW      <- 12 * HOUR

build_group <- function(group) {
  name <- sprintf('group_%02d.parquet', group)
  query(con, "
    WITH trips AS (SELECT * FROM read_parquet('{table}/{name}')),
    working AS (                                  -- records that show the driver at work, in time order
      SELECT trip_id, driver_id, pickup_utc_s, dropoff_utc_s,
             max(dropoff_utc_s) OVER (PARTITION BY driver_id ORDER BY pickup_utc_s, trip_number
                                      ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING) AS last_dropoff_before
      FROM trips
      WHERE time_ok AND dropoff_utc_s - pickup_utc_s <= {shift_break}),
    numbered AS (                                 -- a new shift starts after six hours without a passenger
      SELECT *, sum(CASE WHEN last_dropoff_before IS NULL OR pickup_utc_s - last_dropoff_before >= {shift_break}
                         THEN 1 ELSE 0 END) OVER (PARTITION BY driver_id ORDER BY pickup_utc_s, trip_id) AS shift
      FROM working),
    shifts AS (
      SELECT driver_id, shift, min(pickup_utc_s) AS shift_start, max(dropoff_utc_s) AS shift_end
      FROM numbered GROUP BY driver_id, shift),
    records AS (                                  -- the working records with what the outcomes need
      SELECT n.*, t.trip_ok, t.receipts_ok, t.payment_type, t.trip_distance, t.fare_amount, t.tip_amount
      FROM numbered n JOIN trips t USING (trip_id)),
    events AS (
      SELECT e.event_id, e.driver_id, e.dropoff_utc_s, s.shift_end
      FROM read_parquet('{events}/{name}') e
      JOIN numbered n ON n.trip_id = e.event_id
      JOIN shifts s ON s.driver_id = n.driver_id AND s.shift = n.shift),
    work AS (                                     -- the part of each shift that falls in hours 2 to 12
      SELECT e.event_id,
             sum(least(s.shift_end, e.dropoff_utc_s + {window}) - greatest(s.shift_start, e.dropoff_utc_s + {early})) AS work_late_s
      FROM events e JOIN shifts s ON s.driver_id = e.driver_id
       AND s.shift_end > e.dropoff_utc_s + {early} AND s.shift_start < e.dropoff_utc_s + {window}
      GROUP BY e.event_id),
    followed AS (
      SELECT e.event_id,
             count(r.trip_id) FILTER (WHERE r.pickup_utc_s > e.dropoff_utc_s + {early})                      AS pickups_late,
             coalesce(sum(greatest(0, least(r.dropoff_utc_s, e.dropoff_utc_s + {window})
                                      - greatest(r.pickup_utc_s, coalesce(r.last_dropoff_before, r.pickup_utc_s),
                                                 e.dropoff_utc_s + {early})))
                        FILTER (WHERE r.trip_id IS NOT NULL), 0)                                             AS occupied_late_s,
             sum(r.trip_distance)                  FILTER (WHERE r.trip_ok AND r.pickup_utc_s > e.dropoff_utc_s + {early}) AS miles_late,
             sum(r.dropoff_utc_s - r.pickup_utc_s) FILTER (WHERE r.trip_ok AND r.pickup_utc_s > e.dropoff_utc_s + {early}) AS seconds_late,
             sum(r.tip_amount)  FILTER (WHERE r.payment_type = 'CRD' AND r.receipts_ok)                       AS card_tips_12,
             sum(r.fare_amount) FILTER (WHERE r.payment_type = 'CRD' AND r.receipts_ok)                       AS card_fares_12
      FROM events e LEFT JOIN records r
        ON r.driver_id = e.driver_id AND r.pickup_utc_s >= e.dropoff_utc_s AND r.pickup_utc_s <= e.dropoff_utc_s + {window}
      GROUP BY e.event_id)
    SELECT e.event_id, e.shift_end - e.dropoff_utc_s AS to_shift_end_s, coalesce(w.work_late_s, 0) AS work_late_s, f.* EXCLUDE (event_id)
    FROM events e JOIN followed f USING (event_id) LEFT JOIN work w USING (event_id)",
    table = table, events = events, name = name, shift_break = SHIFT_BREAK, early = EARLY, window = WINDOW)
}

built <- rbindlist(lapply(seq_len(STAGING_BUCKETS) - 1L, build_group))
dbDisconnect(con, shutdown = TRUE)

cohort <- as.data.table(readRDS(file.path(PANELS, sprintf('event_panel_%s.rds', yr))))[earnings == TRUE, .(event_id)]
labour <- built[cohort, on = 'event_id']
stopifnot(!anyNA(labour$to_shift_end_s), !anyDuplicated(labour$event_id))            # every cohort event has its shift

labour[, `:=`(remaining_shift  = pmin(to_shift_end_s / 60, 720),
              ends_4h          = 100 * as.numeric(to_shift_end_s <= 4 * HOUR),
              ends_8h          = 100 * as.numeric(to_shift_end_s <= 8 * HOUR),
              work_minutes     = work_late_s / 60,
              occupied_minutes = occupied_late_s / 60,
              vacant_minutes   = (work_late_s - occupied_late_s) / 60)]
labour[, pickups_per_hour := fifelse(work_late_s > 0, pickups_late / (work_late_s / HOUR), NA_real_)]
labour[, speed            := fifelse(!is.na(seconds_late) & seconds_late > 0, miles_late / (seconds_late / HOUR), NA_real_)]
labour[, tip_rate         := fifelse(!is.na(card_fares_12) & card_fares_12 > 0, 100 * card_tips_12 / card_fares_12, NA_real_)]

# Checks: time at work is within the ten hours; time with a passenger is within time at work; a pickup means work.
stopifnot(labour[, all(to_shift_end_s >= 0)],
          labour[, all(work_minutes >= 0 & work_minutes <= 600 + 1e-6)],
          labour[, all(occupied_minutes >= 0 & vacant_minutes >= -1e-6)],
          labour[pickups_late > 0, mean(work_late_s == 0)] < 1e-4)   # only a trip that starts exactly at hour 12 leaves no time at work
columns <- c('event_id', 'remaining_shift', 'ends_4h', 'ends_8h', 'pickups_late', 'work_minutes', 'occupied_minutes',
             'vacant_minutes', 'pickups_per_hour', 'speed', 'tip_rate')
saveRDS(labour[, ..columns], file.path(PANELS, sprintf('labour_%s.rds', yr)))

say('LABOUR_COMPLETE', yr, 'events', nrow(labour))
print(labour[, lapply(.SD, function(x) round(mean(x, na.rm = TRUE), 2)), .SDcols = columns[-1]])
print(labour[, lapply(.SD, function(x) sum(is.na(x))), .SDcols = columns[-1]])
