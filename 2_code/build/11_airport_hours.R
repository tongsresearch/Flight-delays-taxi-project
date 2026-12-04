# 11_airport_hours.R — the airport as a whole, hour by hour: every taxi pickup at JFK and LaGuardia, and who made it.
#   Rscript 2_code/build/11_airport_hours.R 2011
#
# In : <DATA>/<year>/trip_table/, <PANELS>/event_panel_<year>.rds, <PANELS>/flight_hours_<year>.rds
# Out: <PANELS>/airport_hours_<year>.rds    one row per airport and clock hour of the sample:
#        date, wh, the hour's controls, landings
#        pickups           usable trips (trip_ok) that start at the airport in the hour
#        receipts          fare + tip of those whose receipts are known (receipts_ok), in dollars
#        receipts_unknown  how many of the pickups have no known receipts
#        card_trips, tip_dollars, tip_rate   card trips with known receipts: their number, the mean tip per trip,
#                          and tips as a percentage of fares; the last two are missing if there is no card trip
#      <PANELS>/ledger_<year>.rds           airport x hour x class: pickups and receipts, 16 classes per hour
#      <PANELS>/ledger_present_<year>.rds   airport x hour x k (2..5): pickups and receipts of drivers who were at
#                                           the airport around hour t-k (dropped_*: a drop-off; seen_*: a drop-off or a pickup)
#
# The sample hours (rule H1) are the airport-hours of the event panel.
# Class of a pickup (rule H4): where its driver's previous record ended, and how many clock hours before.
#   j0..j6     at this airport, 0..6 clock hours before the hour of the pickup
#   e0..e6     at a known place elsewhere, 0..6 clock hours before
#   unlocated  a previous record within six clock hours whose place is not known, or whose times are not usable
#   start      no previous record, or one that ended more than six clock hours before
# Present around hour t-k (rule H5): the same driver was seen at this airport in clock hours t-k-2 to t-k+1,
# that is, k-1 to k+2 clock hours before the hour of the pickup.
source('2_code/config.R')
yr    <- year_arg()
table <- year_dir(yr, 'trip_table')
con   <- open_db()

RETURN  <- 2:5
CLASSES <- c(paste0('j', 0:6), paste0('e', 0:6), 'unlocated', 'start')
present <- function(prefix, condition) paste(sprintf(
  'coalesce(max(CASE WHEN %s AND p.hour_key - v.hour_key BETWEEN %d AND %d THEN 1 ELSE 0 END), 0) AS %s_%d',
  condition, RETURN - 1, RETURN + 2, prefix, RETURN), collapse = ',\n             ')

build_group <- function(group) {
  run(con, "
    CREATE OR REPLACE TEMP TABLE orders AS
    WITH trips AS (
      SELECT trip_id, driver_id, pickup_place, dropoff_place, pickup_utc_s, dropoff_utc_s, time_ok, trip_ok, receipts_ok,
             payment_type, fare_amount, tip_amount,
             lag(trip_id)       OVER in_order AS previous_id,
             lag(time_ok)       OVER in_order AS previous_time_ok,
             lag(dropoff_place) OVER in_order AS previous_place,
             lag(dropoff_utc_s) OVER in_order AS previous_dropoff
      FROM read_parquet('{table}/group_{group}.parquet')
      WINDOW in_order AS (PARTITION BY driver_id ORDER BY trip_number)),
    pickups AS (
      SELECT *, pickup_place AS airport, CAST(floor(pickup_utc_s / 3600) AS INTEGER) AS hour_key,
             CASE WHEN previous_time_ok AND previous_dropoff <= pickup_utc_s
                  THEN floor(pickup_utc_s / 3600) - floor(previous_dropoff / 3600) END AS hours_since
      FROM trips WHERE trip_ok AND pickup_place IN ('JFK', 'LGA')),
    visits AS (                                   -- every time a driver is seen at an airport
      SELECT driver_id, dropoff_place AS airport, dropoff_utc_s AS seen, CAST(floor(dropoff_utc_s / 3600) AS INTEGER) AS hour_key, TRUE AS dropped
      FROM trips WHERE time_ok AND dropoff_place IN ('JFK', 'LGA')
      UNION ALL
      SELECT driver_id, pickup_place, pickup_utc_s, CAST(floor(pickup_utc_s / 3600) AS INTEGER), FALSE
      FROM trips WHERE time_ok AND pickup_place IN ('JFK', 'LGA')),
    flags AS (
      SELECT p.trip_id,
             {dropped},
             {seen}
      FROM pickups p LEFT JOIN visits v
        ON v.driver_id = p.driver_id AND v.airport = p.airport AND v.seen <= p.pickup_utc_s AND v.seen > p.pickup_utc_s - 9 * 3600
      GROUP BY p.trip_id)
    SELECT p.airport, p.hour_key, p.receipts_ok, p.payment_type, p.fare_amount, p.tip_amount,
           CASE WHEN p.receipts_ok THEN p.fare_amount + p.tip_amount END AS receipts,
           CASE WHEN p.previous_id IS NULL             THEN 'start'
                WHEN p.hours_since IS NULL             THEN 'unlocated'
                WHEN p.hours_since > 6                 THEN 'start'
                WHEN p.previous_place IS NULL          THEN 'unlocated'
                WHEN p.previous_place = p.airport      THEN 'j' || CAST(CAST(p.hours_since AS INTEGER) AS VARCHAR)
                ELSE                                        'e' || CAST(CAST(p.hours_since AS INTEGER) AS VARCHAR) END AS class,
           f.* EXCLUDE (trip_id)
    FROM pickups p JOIN flags f USING (trip_id)",
    table = table, group = sprintf('%02d', group), dropped = present('dropped', 'v.dropped'), seen = present('seen', 'TRUE'))

  list(
    ledger = query(con, "SELECT airport, hour_key, class, count(*) AS pickups, coalesce(sum(receipts), 0) AS receipts,
                                count(*) FILTER (WHERE NOT receipts_ok) AS receipts_unknown
                         FROM orders GROUP BY airport, hour_key, class"),
    present = query(con, "SELECT airport, hour_key, {sums} FROM orders GROUP BY airport, hour_key",
                    sums = paste(sprintf('sum(%1$s_%2$d) AS %1$s_pickups_%2$d, coalesce(sum(%1$s_%2$d * receipts), 0) AS %1$s_receipts_%2$d',
                                         rep(c('dropped', 'seen'), each = length(RETURN)), RETURN), collapse = ', ')),
    tips = query(con, "SELECT airport, hour_key, count(*) AS card_trips, sum(tip_amount) AS tips, sum(fare_amount) AS fares
                       FROM orders WHERE receipts_ok AND payment_type = 'CRD' GROUP BY airport, hour_key"))
}

groups  <- lapply(seq_len(STAGING_BUCKETS) - 1L, build_group)
dbDisconnect(con, shutdown = TRUE)
total   <- function(part, by) rbindlist(lapply(groups, `[[`, part))[, lapply(.SD, sum), by = by]
ledger  <- total('ledger',  c('airport', 'hour_key', 'class'))
present <- total('present', c('airport', 'hour_key'))
tips    <- total('tips',    c('airport', 'hour_key'))
stopifnot(all(ledger$class %chin% CLASSES))

# ---- the sample hours, their controls and landings (rule H1) ------------------------------------------------------
HOUR_COLUMNS <- c('airport', 'hour_key', 'date', 'wh', 'delay10', 'cancel10', 'scheduled_n', 'scheduled_sq',
                  'wind', 'wind_sq', 'vis', 'vis_sq', 'temp', 'temp_sq', 'precip_observed', 'precip_missing')
hours <- unique(as.data.table(readRDS(file.path(PANELS, sprintf('event_panel_%s.rds', yr))))[, ..HOUR_COLUMNS])
stopifnot(!anyDuplicated(hours[, .(airport, hour_key)]))
flights <- as.data.table(readRDS(file.path(PANELS, sprintf('flight_hours_%s.rds', yr))))
hours[flights, on = .(airport, hour_key), landings := i.landings]

all_pickups <- ledger[, .(pickups = sum(pickups), receipts = sum(receipts), receipts_unknown = sum(receipts_unknown)), by = .(airport, hour_key)]
hours <- merge(hours, all_pickups, by = c('airport', 'hour_key'), all.x = TRUE)
hours <- merge(hours, tips, by = c('airport', 'hour_key'), all.x = TRUE)
for (v in c('pickups', 'receipts', 'receipts_unknown', 'card_trips')) set(hours, which(is.na(hours[[v]])), v, 0)   # no pickup in the hour: a count of zero
hours[, `:=`(tip_dollars = tips / card_trips, tip_rate = fifelse(fares > 0, 100 * tips / fares, NA_real_))]       # missing without a card trip
hours[, c('tips', 'fares') := NULL]

# ---- the ledger, balanced: every class in every sample hour -------------------------------------------------------
ledger_panel <- hours[, .(class = CLASSES), by = .(airport, hour_key)]
ledger_panel[ledger, on = .(airport, hour_key, class), `:=`(pickups = i.pickups, receipts = i.receipts)]
ledger_panel[is.na(pickups), `:=`(pickups = 0, receipts = 0)]

present_long <- melt(present, id.vars = c('airport', 'hour_key'))
present_long[, c('who', 'what', 'k') := tstrsplit(variable, '_')]
present_wide <- dcast(present_long, airport + hour_key + k ~ who + what, value.var = 'value')
present_panel <- hours[, .(k = as.character(RETURN)), by = .(airport, hour_key)]
present_panel <- merge(present_panel, present_wide, by = c('airport', 'hour_key', 'k'), all.x = TRUE)
for (v in setdiff(names(present_panel), c('airport', 'hour_key', 'k'))) set(present_panel, which(is.na(present_panel[[v]])), v, 0)
present_panel[, k := as.integer(k)]

# Checks: the classes add up to the hour; drivers seen include drivers who dropped off; neither exceeds the hour.
sums <- ledger_panel[, .(pickups = sum(pickups), receipts = sum(receipts)), by = .(airport, hour_key)][hours, on = .(airport, hour_key)]
both <- present_panel[hours, on = .(airport, hour_key)]
stopifnot(!anyNA(hours[, .(landings, pickups, receipts)]),
          nrow(ledger_panel) == nrow(hours) * length(CLASSES),
          sums[, all(pickups == i.pickups & abs(receipts - i.receipts) < 0.005)],
          both[, all(dropped_pickups <= seen_pickups & seen_pickups <= pickups)],
          both[, all(dropped_receipts <= seen_receipts + 0.005 & seen_receipts <= receipts + 0.005)])

saveRDS(hours,         file.path(PANELS, sprintf('airport_hours_%s.rds', yr)))
saveRDS(ledger_panel,  file.path(PANELS, sprintf('ledger_%s.rds', yr)))
saveRDS(present_panel, file.path(PANELS, sprintf('ledger_present_%s.rds', yr)))

say('AIRPORT_HOURS_COMPLETE', yr, 'airport-hours', nrow(hours), '| pickups', hours[, sum(pickups)],
    '| without known receipts', hours[, sum(receipts_unknown)], '| hours without a card trip', hours[, sum(card_trips == 0)])
print(hours[, .(hours = .N, pickups = round(mean(pickups), 1), receipts = round(mean(receipts)), landings = round(mean(landings), 1),
                tip_dollars = round(mean(tip_dollars, na.rm = TRUE), 2), tip_rate = round(mean(tip_rate, na.rm = TRUE), 2)), by = airport])
print(ledger_panel[, .(pickups = sum(pickups)), by = class][, share := round(100 * pickups / sum(pickups), 1)][])
