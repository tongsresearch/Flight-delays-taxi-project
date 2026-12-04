# 07_flights.R — the flights scheduled to arrive at JFK and LaGuardia, and one row per airport and hour.
#   Rscript 2_code/build/07_flights.R 2011
#
# In : 1_raw_data/flights/bts_YYYY_MM.parquet   BTS On-Time Performance: US domestic flights with destination JFK or LGA
#      1_raw_data/airport_timezones.csv         the time zone of every origin airport
# Out: <DATA>/<year>/flights.rds         one row per flight scheduled to arrive in the year, with its origin and its scheduled
#                                        departure and arrival as moments in UTC
#      <PANELS>/flight_hours_<year>.rds  one row per airport and clock hour of the year:
#        hour_key      the hour, as UTC hours since 1970;  hour_local: the same hour on a New York clock (a label)
#        scheduled_n   flights scheduled to arrive in the hour
#        cancelled_n, diverted_n, arrived_n   of those: cancelled, diverted, arrived at the airport
#        delay10       mean arrival delay of the flights that arrived, early arrivals counted as zero, in units of
#                      10 minutes; missing if no flight scheduled in the hour arrived
#        cancel10      share of the scheduled flights that were cancelled or diverted (neither reaches the airport
#                      as scheduled), in units of 10 percentage points; missing if no flight was scheduled in the hour
#        landings      flights that actually arrived in the hour, whenever they were scheduled
# A flight belongs to the hour of its SCHEDULED arrival for delay10 and cancel10, and to the hour of its ACTUAL
# arrival for landings.
source('2_code/config.R')
yr  <- year_arg()
con <- open_db()

# ---- 1. read the year, and the December before it (a flight scheduled on 31 December can land on 1 January) ----
months <- c(sprintf('%d_12', as.integer(yr) - 1L), sprintf('%s_%02d', yr, 1:12))
files  <- file.path(RAW, 'flights', sprintf('bts_%s.parquet', months))
stopifnot(file.exists(files))
flights <- query(con, "
  SELECT Dest AS airport, Origin AS origin, FlightDate AS departure_date,
         CRSDepTime AS scheduled_departure, CRSElapsedTime AS scheduled_minutes, CRSArrTime AS scheduled_arrival,
         ArrTime AS actual_arrival, ArrDelay AS arrival_delay, Cancelled = 1 AS cancelled, Diverted = 1 AS diverted
  FROM read_parquet([{files}])", files = paste(sprintf("'%s'", files), collapse = ', '))
dbDisconnect(con, shutdown = TRUE)
stopifnot(flights$airport %in% AIRPORTS)

# ---- 2. the scheduled arrival as a moment in UTC (rule B1) -----------------------------------------------------
# scheduled departure, on the clock of the origin airport, plus the scheduled flight time
zones <- unique(fread(file.path(RAW, 'airport_timezones.csv'))[iata != '', .(origin = iata, tz)], by = 'origin')
flights[zones, tz := i.tz, on = 'origin']
stopifnot(!anyNA(flights$tz))

clock_minutes <- function(hhmm) hhmm %/% 100 * 60 + hhmm %% 100          # 1050 -> 650 minutes after midnight
local_to_utc  <- function(date, hhmm, tz) {                               # a date and clock time in one time zone -> UTC seconds
  wall <- as.POSIXct(paste(date, '00:00:00'), tz = 'UTC') + 60 * clock_minutes(hhmm)
  as.numeric(as.POSIXct(format(wall, '%Y-%m-%d %H:%M:%S', tz = 'UTC'), tz = tz))
}
new_york_clock <- function(utc_s) clock_minutes(as.integer(format(as.POSIXct(utc_s, origin = '1970-01-01', tz = 'UTC'), '%H%M', tz = NY)))

flights[, scheduled_utc := local_to_utc(departure_date, scheduled_departure, tz[1]) + 60 * scheduled_minutes, by = tz]
# the moment, shown on a New York clock, must be the published scheduled arrival time
flights[, reproduced := (new_york_clock(scheduled_utc) - clock_minutes(scheduled_arrival)) %% 1440 == 0]
flights[is.na(reproduced), reproduced := FALSE]

# ---- 3. the year, and what happened to each flight (rules B2, B3, B6) ------------------------------------------
first_hour <- utc(sprintf('%s-01-01 00:00:00', yr)) / HOUR
end_hour   <- utc(sprintf('%d-01-01 00:00:00', as.integer(yr) + 1L)) / HOUR
in_year    <- function(utc_s) !is.na(utc_s) & utc_s >= first_hour * HOUR & utc_s < end_hour * HOUR

not_reproduced <- flights[in_year(scheduled_utc) | is.na(scheduled_utc), sum(!reproduced)]
flights <- flights[reproduced == TRUE]
flights[, arrived     := !cancelled & !diverted & !is.na(arrival_delay)]
flights[, late_min    := pmax(arrival_delay, 0)]                          # an early arrival is zero delay
flights[, arrived_utc := scheduled_utc + 60 * arrival_delay]
# the actual arrival, shown on a New York clock, must be the published actual arrival time
stopifnot(flights[arrived == TRUE, all((new_york_clock(arrived_utc) - clock_minutes(actual_arrival)) %% 1440 == 0)])

# ---- 4. one row per airport and hour (rules B4, B5, B7, B8, B9) ------------------------------------------------
scheduled <- flights[in_year(scheduled_utc),
                     .(scheduled_n = .N, cancelled_n = sum(cancelled), diverted_n = sum(diverted), arrived_n = sum(arrived),
                       delay10 = if (any(arrived)) mean(late_min[arrived]) / 10 else NA_real_),
                     by = .(airport, hour_key = floor(scheduled_utc / HOUR))]
landed <- flights[arrived == TRUE & in_year(arrived_utc), .(landings = .N), by = .(airport, hour_key = floor(arrived_utc / HOUR))]

hours <- CJ(airport = AIRPORTS, hour_key = seq(first_hour, end_hour - 1))  # every hour of the year, with or without flights
hours <- merge(merge(hours, scheduled, all.x = TRUE), landed, all.x = TRUE)
for (count in c('scheduled_n', 'cancelled_n', 'diverted_n', 'arrived_n', 'landings')) {
  set(hours, which(is.na(hours[[count]])), count, 0L)                      # no flight in the hour: the count is zero
}
hours[, cancel10 := ifelse(scheduled_n > 0, 10 * (cancelled_n + diverted_n) / scheduled_n, NA_real_)]   # a diverted flight counts as cancelled
hours[, hour_local := format(as.POSIXct(hour_key * HOUR, origin = '1970-01-01', tz = 'UTC'), '%Y-%m-%d %H:00', tz = NY)]
setcolorder(hours, c('airport', 'hour_key', 'hour_local', 'scheduled_n', 'cancelled_n', 'diverted_n', 'arrived_n',
                     'delay10', 'cancel10', 'landings'))

# Checks: every flight is in exactly one scheduled hour and at most one landing hour; delay exists exactly where a flight arrived.
kept <- flights[in_year(scheduled_utc)]
stopifnot(nrow(hours) == 2 * (end_hour - first_hour),
          sum(hours$scheduled_n) == nrow(kept),
          hours[, all(scheduled_n == cancelled_n + diverted_n + arrived_n)],
          sum(hours$landings) == flights[arrived == TRUE, sum(in_year(arrived_utc))],
          hours[, all(is.na(delay10) == (arrived_n == 0))],
          hours[, all(is.na(cancel10) == (scheduled_n == 0))],
          hours[!is.na(delay10), all(delay10 >= 0)])

dir.create(PANELS, showWarnings = FALSE)
saveRDS(kept[, .(airport, origin, departure_utc = scheduled_utc - 60 * scheduled_minutes, scheduled_utc, cancelled, diverted, arrived, late_min, arrived_utc)],
        year_dir(yr, 'flights.rds'))
saveRDS(hours, file.path(PANELS, sprintf('flight_hours_%s.rds', yr)))

say('FLIGHTS_COMPLETE', yr, 'flights', nrow(kept), '| scheduled arrival not reproduced, left out:', not_reproduced)
print(hours[, .(hours = .N, no_flight_scheduled = sum(scheduled_n == 0), none_arrived = sum(scheduled_n > 0 & arrived_n == 0),
                flights = sum(scheduled_n), cancelled = sum(cancelled_n), diverted = sum(diverted_n), landings = sum(landings),
                mean_delay_min = round(10 * mean(delay10, na.rm = TRUE), 1), mean_cancelled_pct = round(10 * mean(cancel10, na.rm = TRUE), 2)),
            by = airport])
