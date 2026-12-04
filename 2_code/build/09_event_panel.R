# 09_event_panel.R — the table the event regressions read: one row per airport drop-off in the sample.
#   Rscript 2_code/build/09_event_panel.R 2011
#
# In : <DATA>/<year>/events/                 airport drop-off events (step 8)
#      <PANELS>/flight_hours_<year>.rds      flights by airport and hour (step 7)
#      1_raw_data/weather/<year>/iem_<airport>.csv  weather reports of the two airports (Iowa Environmental Mesonet)
# Out: <PANELS>/event_panel_<year>.rds
#   keys       event_id, driver_id, airport, dropoff_utc_s, hour_key
#   cells      date, wh (weekday x hour of day, 0..167), origin (pickup place of the trip into the airport)
#   exposure   delay10, cancel10 of the drop-off hour
#   controls   scheduled_n, scheduled_sq, inbound_minutes, inbound_miles,
#              wind, wind_sq, vis, vis_sq, temp, temp_sq, precip_observed, precip_missing
#   next pickup within 60 minutes, each 0 or 100: next_same, next_manhattan, next_other_airport, next_elsewhere,
#              next_none, next_unlocated (these six add up to 100); next_outside, next_any (sums of the located ones);
#              place_120, place_720, wait_minutes as in the event table
#   next pickup with no time limit: next_located (TRUE if the driver's next record of the year is a usable trip with a
#              known place), next_observed_same (0 or 100: it starts at the airport of the drop-off; missing if not located)
#   receipts   receipts_1 .. receipts_12, receipts_late (hours 2 to 12), receipts_2_same, receipts_2_outside,
#              pickups_2, occupied_2, any_pickup_2 (0 or 100)
#   earnings   TRUE if receipts are complete for twelve hours (the earnings cohort)
#      <DATA>/<year>/sample_flow.csv         how many events each sample rule keeps
#
# Sample (rules S1 to S5): flights were scheduled to arrive in the drop-off hour; at least one arrived, so delay
# is defined; the controls are known; both airports have an event in the clock hour; not in the Sandy days.
source('2_code/config.R')
yr  <- year_arg()
con <- open_db()
events <- query(con, "SELECT * EXCLUDE (dropoff_local) FROM read_parquet('{folder}/*.parquet')", folder = year_dir(yr, 'events'))
dbDisconnect(con, shutdown = TRUE)
stopifnot(!anyDuplicated(events$event_id))
events[, hour_key := floor(dropoff_utc_s / HOUR)]                                   # rule G1

# ---- 1. the airport-hour: flights, weather, calendar cells -------------------------------------------------------
hours <- as.data.table(readRDS(file.path(PANELS, sprintf('flight_hours_%s.rds', yr))))
hours <- hours[, .(airport, hour_key, delay10, cancel10, scheduled_n, arrived_n)]   # rule G2

# Weather (rule G3): the latest report at or before the start of the hour, if it is at most two hours old.
READINGS <- c(wind = 'sknt', vis = 'vsby', temp = 'tmpf', precip = 'p01i')          # knots, miles, Fahrenheit, inches
for (a in AIRPORTS) {
  reports <- fread(file.path(RAW, 'weather', yr, sprintf('iem_%s.csv', a)), na.strings = c('M', ''))
  reports[, time := as.numeric(as.POSIXct(valid, tz = 'UTC'))]
  reports <- unique(reports[order(time)], by = 'time')
  rows   <- which(hours$airport == a)
  start  <- hours$hour_key[rows] * HOUR
  latest <- findInterval(start, reports$time)                                       # index of the latest report, 0 if none
  usable <- latest > 0 & start - reports$time[pmax(latest, 1L)] <= 2 * HOUR
  for (v in names(READINGS)) {
    value <- as.numeric(reports[[READINGS[[v]]]])[pmax(latest, 1L)]
    value[!usable] <- NA_real_
    set(hours, rows, v, value)
  }
}
# Precipitation is often not reported (in 2011, in most hours without rain). The amount is then entered as zero
# together with an indicator that it was not reported, so that the regression does not read it as a measured zero.
hours[, precip_missing  := as.integer(is.na(precip))]
hours[, precip_observed := fifelse(is.na(precip), 0, precip)]
hours[, `:=`(scheduled_sq = scheduled_n^2, wind_sq = wind^2, vis_sq = vis^2, temp_sq = temp^2)]

clock <- as.POSIXlt(hours$hour_key * HOUR, origin = '1970-01-01', tz = NY)          # the hour on a New York clock (rule G4)
hours[, date := as.Date(format(clock, '%Y-%m-%d'))]
hours[, wh   := clock$wday * 24L + clock$hour]

events <- merge(events, hours, by = c('airport', 'hour_key'), all.x = TRUE, sort = FALSE)
stopifnot(!anyNA(events$scheduled_n))                                               # every event found its hour

# ---- 2. the sample: each rule and how many events it keeps (rules S1 to S5) --------------------------------------
CONTROLS <- c('scheduled_n', 'scheduled_sq', 'inbound_minutes', 'inbound_miles',
              'wind', 'wind_sq', 'vis', 'vis_sq', 'temp', 'temp_sq', 'precip_observed', 'precip_missing')
has_flights  <- events$scheduled_n > 0
has_delay    <- has_flights & events$arrived_n > 0
has_controls <- has_delay & complete.cases(events[, c(CONTROLS, 'cancel10', 'origin'), with = FALSE])
both_airports <- events[has_controls, .(airports = uniqueN(airport)), by = hour_key][airports == length(AIRPORTS), hour_key]
in_both      <- has_controls & events$hour_key %in% both_airports
in_sample    <- in_both & !(events$date >= SANDY[1] & events$date <= SANDY[2])

flow <- data.table(
  rule = c('airport drop-off events',
           'S1 flights were scheduled to arrive in the drop-off hour',
           'S2 at least one of them arrived, so delay is defined',
           'S3 weather and inbound-trip controls are known',
           'S4 both airports have an event in the clock hour',
           'S5 outside the Sandy days: the matching cohort'),
  kept = c(nrow(events), sum(has_flights), sum(has_delay), sum(has_controls), sum(in_both), sum(in_sample)))
events <- events[in_sample]

# ---- 3. outcomes (rule G5) -----------------------------------------------------------------------------------------
is_place <- function(places) 100 * as.numeric(events$place_60 %chin% places)        # 0 or 100, so slopes read as percentage points
LOCATED  <- c('same', 'manhattan', 'other_airport', 'elsewhere')
events[, `:=`(next_same          = is_place('same'),
              next_manhattan     = is_place('manhattan'),
              next_other_airport = is_place('other_airport'),
              next_elsewhere     = is_place('elsewhere'),
              next_none          = is_place('none'),
              next_unlocated     = is_place('unlocated'),
              next_outside       = is_place(setdiff(LOCATED, 'same')),
              next_any           = is_place(LOCATED))]
# The next record whenever it comes: located if it exists, the gap is known, it is a usable trip, and it is not
# at the other airport within five minutes (rule D4).
events[, next_located := !is.na(next_trip_id) & !is.na(minutes_to_next) & minutes_to_next >= 0 & next_ok &
                         !(next_pickup_place %chin% AIRPORTS & next_pickup_place != airport & minutes_to_next < 5)]
events[, next_observed_same := fifelse(next_located, 100 * as.numeric(next_pickup_place == airport), NA_real_)]
events[, any_pickup_2  := 100 * as.numeric(pickups_2 >= 1)]
events[, receipts_late := receipts_12 - receipts_2]
events[, earnings     := !is.na(receipts_12)]
flow <- rbind(flow, list('of which: receipts complete for two hours', events[, sum(!is.na(receipts_2))]),
                    list('of which: receipts complete for twelve hours: the earnings cohort', sum(events$earnings)))

# ---- 4. checks and save --------------------------------------------------------------------------------------------
stopifnot(!is.unsorted(rev(flow$kept[1:6])),                                        # each rule keeps a subset
          !anyNA(events[, c('delay10', 'cancel10', CONTROLS, 'origin', 'date', 'wh'), with = FALSE]),
          events[, all(next_same + next_manhattan + next_other_airport + next_elsewhere + next_none + next_unlocated == 100)],
          events[, uniqueN(airport), by = hour_key][, all(V1 == 2)],
          events[, all(delay10 >= 0 & cancel10 >= 0 & cancel10 <= 10)],
          events[place_720 %chin% LOCATED, all(next_located)],                      # located within 12 h implies located
          events[!is.na(receipts_2), all(abs(receipts_2_same + receipts_2_outside - receipts_2) < 1e-6)],
          yr != '2011' || flow$kept[5] == flow$kept[6])                             # Sandy removes nothing in 2011

columns <- c('event_id', 'driver_id', 'airport', 'dropoff_utc_s', 'hour_key', 'date', 'wh', 'origin', 'delay10', 'cancel10', CONTROLS,
             'next_same', 'next_manhattan', 'next_other_airport', 'next_elsewhere', 'next_none', 'next_unlocated', 'next_outside', 'next_any',
             'place_120', 'place_720', 'wait_minutes', 'next_located', 'next_observed_same',
             paste0('receipts_', 1:12), 'receipts_late', 'receipts_2_same', 'receipts_2_outside',
             'pickups_2', 'occupied_2', 'any_pickup_2', 'earnings')
setorder(events, driver_id, dropoff_utc_s)
saveRDS(events[, ..columns], file.path(PANELS, sprintf('event_panel_%s.rds', yr)))
fwrite(flow, year_dir(yr, 'sample_flow.csv'))

say('EVENT_PANEL_COMPLETE', yr, 'events', nrow(events), '| clock hours', uniqueN(events$hour_key), '| drivers', uniqueN(events$driver_id))
print(flow)
print(events[, .(events = .N, delay_min = round(10 * mean(delay10), 1), cancelled_pct = round(10 * mean(cancel10), 2),
                 next_same = round(mean(next_same), 2), next_none = round(mean(next_none), 2), next_unlocated = round(mean(next_unlocated), 2),
                 receipts_2 = round(mean(receipts_2, na.rm = TRUE), 2), receipts_12 = round(mean(receipts_12, na.rm = TRUE), 2)), by = airport])
