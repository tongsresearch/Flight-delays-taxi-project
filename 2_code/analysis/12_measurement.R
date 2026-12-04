# 12_measurement.R — Section 8 (What the estimates can and cannot support): the three measurement checks quoted
#                    in the text. The one analysis script that reads the trip table.
#   Rscript 2_code/analysis/12_measurement.R 2011
#
# In : <PANELS>/event_panel_<year>.rds, <DATA>/<year>/events/, <DATA>/<year>/trip_table/
# Out: <RESULTS>/measurement_<year>.csv            equation (2), one row per outcome, term and scope
#      <RESULTS>/measurement_support_<year>.csv    the counts and means behind the three checks
#
# Every regression is equation (2) (see functions.R) on the drop-offs with complete twelve-hour receipts.
#   R  Receipts with the surcharge: fare + tip + surcharge over the first two hours. The surcharge field holds the
#      night ($0.50) and weekday peak ($1.00) charges; the paper's receipts are fare + tip.
#   U  "Unlocated" next pickups classed by their recorded place. A next record within 60 minutes that fails a
#      quality screen (no distance, meter mismatch, ...) is unlocated in the paper even when its pickup place was
#      recorded. Here such a record counts at its recorded place. The rule that a pickup at the other airport
#      within five minutes of the drop-off is not located is kept.
#   V  Without the driver identifiers that have more than HIGH_VOLUME trips in the year (possibly shared).
source('2_code/config.R')
source('2_code/analysis/functions.R')
yr     <- task_arg(years = MAIN_YEAR, exhibits = FALSE)
cohort <- read_cohort(yr)
HIGH_VOLUME <- 12000L

# ---- what the event panel does not carry: the surcharge, the next record, the driver's trips in the year -----------------
con <- open_db()
surcharge <- rbindlist(lapply(seq_len(STAGING_BUCKETS) - 1L, function(g) query(con, "
  SELECT e.event_id, coalesce(sum(r.surcharge), 0) AS surcharge_2
  FROM read_parquet('{events}') e
  LEFT JOIN read_parquet('{trips}') r
    ON r.driver_id = e.driver_id AND r.pickup_utc_s >= e.dropoff_utc_s AND r.pickup_utc_s <= e.dropoff_utc_s + {two_hours}
  GROUP BY e.event_id",
  events = year_dir(yr, 'events', sprintf('group_%02d.parquet', g)), trips = year_dir(yr, 'trip_table', sprintf('group_%02d.parquet', g)),
  two_hours = 2 * HOUR)))
next_record <- query(con, "SELECT event_id, next_pickup_place, next_ok, minutes_to_next FROM read_parquet('{folder}/*.parquet')", folder = year_dir(yr, 'events'))
volume <- query(con, "SELECT driver_id, count(*) AS driver_trips, count(DISTINCT vehicle_id) AS driver_vehicles FROM read_parquet('{folder}/*.parquet') GROUP BY driver_id",
                folder = year_dir(yr, 'trip_table'))
dbDisconnect(con, shutdown = TRUE)
cohort[surcharge,   on = 'event_id',  surcharge_2 := i.surcharge_2]
cohort[next_record, on = 'event_id',  `:=`(next_pickup_place = i.next_pickup_place, next_ok = i.next_ok, minutes_to_next = i.minutes_to_next)]
cohort[volume,      on = 'driver_id', driver_trips := i.driver_trips]
stopifnot(!anyNA(cohort$surcharge_2), !anyNA(cohort$driver_trips))

# ---- R. receipts with the surcharge -------------------------------------------------------------------------------------------
cohort[, receipts_2_surcharge := receipts_2 + surcharge_2]
R <- estimate_event(cohort, 'receipts_2_surcharge', 'R')

# ---- U. unlocated next pickups classed by their recorded place -----------------------------------------------------------
cohort[, movable := next_unlocated == 100 & !is.na(minutes_to_next) & minutes_to_next >= 0 & minutes_to_next <= 60 & !is.na(next_ok) & !next_ok &
                    !is.na(next_pickup_place) & !(next_pickup_place %chin% AIRPORTS & next_pickup_place != airport & minutes_to_next < 5)]
cohort[, next_same_recorded := next_same + 100 * (movable & next_pickup_place == airport)]
U <- estimate_event(cohort, 'next_same_recorded', 'U')

# ---- V. without the driver identifiers with very many trips ---------------------------------------------------------------
V <- estimate_event(cohort[driver_trips <= HIGH_VOLUME], 'next_same', 'V')

results <- rbind(R, U, V)
save_results(results, 'measurement', yr)
support <- data.table(item = c('drop-offs in the cohort', 'mean surcharge over two hours (dollars)', 'mean two-hour receipts (dollars)',
                               'next record unlocated within 60 minutes', 'of which classed by their recorded place', 'of these at the same airport',
                               sprintf('driver identifiers with more than %d trips in the year', HIGH_VOLUME), 'drop-offs under those identifiers',
                               'most trips recorded under one identifier', 'vehicles used under that identifier'),
                      value = c(nrow(cohort), cohort[, mean(surcharge_2)], cohort[, mean(receipts_2)],
                                cohort[, sum(next_unlocated == 100)], cohort[, sum(movable)], cohort[movable == TRUE, sum(next_pickup_place == airport)],
                                cohort[driver_trips > HIGH_VOLUME, uniqueN(driver_id)], cohort[, sum(driver_trips > HIGH_VOLUME)],
                                volume[, max(driver_trips)], volume[which.max(driver_trips), driver_vehicles]))
save_results(support, 'measurement_support', yr)

say('MEASUREMENT_COMPLETE', yr)
options(width = 220)
print(results[term == 'delay10' & scope == 'Both', .(panel, outcome, estimate = signif(estimate, 4), se = signif(se, 3), p = round(p, 4), n, mean_y = round(mean_y, 3))])
print(support)
