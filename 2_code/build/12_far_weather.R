# 12_far_weather.R — the instrument: bad weather at far-away origins of the flights scheduled into each hour (2011).
#   Rscript 2_code/build/12_far_weather.R 2011
#
# In : <DATA>/<year>/flights.rds          one row per scheduled flight (step 7)
#      1_raw_data/airport_timezones.csv          the position of every origin airport
#      1_raw_data/asos/<year>/<origin>.csv       weather reports of the far origins (Iowa Environmental Mesonet, UTC)
# Out: <PANELS>/far_weather_<year>.rds    one row per airport and clock hour of the year:
#        flights_n    flights scheduled to arrive in the hour
#        missing_n    of those, not at the airport when the hour ends: late past the hour, cancelled or diverted
#        far_n        of those, from an origin at least 500 miles away
#        exposed_n    of the far ones, with bad weather at the origin in the three hours before scheduled departure
#        unknown_n    of the far ones, with no usable weather report in those three hours
#
# Far (rule W1): great-circle distance from the origin to the New York airport of at least 500 miles.
# Bad weather (rule W2), any one of: at least 0.10 inch of rain in the hour; visibility under 3 miles; wind or
# gust of at least 25 knots; a report of thunderstorm, freezing precipitation, snow, snow grains, ice pellets,
# ice crystals or small hail.
# A report is usable (rule W3) if it gives visibility and wind. A far flight with no usable report in its three
# hours is neither exposed nor unexposed: it is counted in unknown_n.
source('2_code/config.R')
yr <- year_arg()
FAR_MILES <- 500; HOURS_BEFORE <- 3
RAIN <- 0.10; VISIBILITY <- 3; WIND <- 25
BAD_CODES <- c('TS', 'FZ', 'SN', 'SG', 'PL', 'IC', 'GS')

flights <- as.data.table(readRDS(year_dir(yr, 'flights.rds')))

# ---- 1. which origins are far (rule W1) -----------------------------------------------------------------------------
place <- unique(fread(file.path(RAW, 'airport_timezones.csv'))[iata != '', .(iata, lat, lon)], by = 'iata')
miles_between <- function(lat1, lon1, lat2, lon2) {                       # great-circle distance
  rad <- pi / 180
  a <- sin((lat2 - lat1) * rad / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin((lon2 - lon1) * rad / 2)^2
  3958.8 * 2 * asin(sqrt(a))
}
flights[place, on = .(origin = iata),  `:=`(origin_lat = i.lat, origin_lon = i.lon)]
flights[place, on = .(airport = iata), `:=`(airport_lat = i.lat, airport_lon = i.lon)]
flights[, miles := miles_between(origin_lat, origin_lon, airport_lat, airport_lon)]
stopifnot(!anyNA(flights$miles))
flights[, far := miles >= FAR_MILES]

# ---- 2. weather reports of the far origins (rules W2, W3) ----------------------------------------------------------
number <- function(x) suppressWarnings(as.numeric(x))
has_bad_code <- function(codes) vapply(strsplit(codes, ' +'), function(tokens) {
  tokens <- sub('^VC', '', sub('^[+-]', '', tokens[nzchar(tokens) & tokens != 'M']))
  pairs  <- unlist(lapply(tokens, function(x) substring(x, seq(1, nchar(x) - 1, 2), seq(2, nchar(x), 2))))   # METAR codes are two letters each
  any(pairs %chin% BAD_CODES)
}, logical(1))
read_station <- function(station) {
  file <- file.path(RAW, 'asos', yr, paste0(station, '.csv'))
  if (!file.exists(file)) return(NULL)
  x <- unique(fread(file, colClasses = 'character', na.strings = character()))
  if (!'gust'    %in% names(x)) x[, gust := 'M']                          # five stations come from an earlier download
  if (!'wxcodes' %in% names(x)) x[, wxcodes := 'M']                       # without gusts and codes (FALLBACK_NOTE.txt)
  x[, time := as.numeric(as.POSIXct(valid, format = '%Y-%m-%d %H:%M', tz = 'UTC'))]
  x <- x[is.finite(time)][order(time)]
  x[, `:=`(rain = fifelse(p01i == 'T', 0, number(p01i)), visibility = number(vsby), wind = pmax(number(sknt), number(gust), na.rm = TRUE))]
  x[, bad    := (!is.na(rain) & rain >= RAIN) | (!is.na(visibility) & visibility < VISIBILITY) | (!is.na(wind) & wind >= WIND) | has_bad_code(wxcodes)]
  x[, usable := !is.na(visibility) & !is.na(wind)]
  x[, .(station, time, bad, usable)]
}
flights[, c('bad_reports', 'usable_reports') := NA_real_]
for (station in flights[far == TRUE, unique(origin)]) {
  reports <- read_station(station)
  if (is.null(reports)) next                                              # no file: the flights stay unknown
  rows  <- which(flights$far & flights$origin == station)
  until <- findInterval(flights$departure_utc[rows], reports$time, left.open = TRUE)                    # reports up to departure
  from  <- findInterval(flights$departure_utc[rows] - HOURS_BEFORE * HOUR, reports$time, left.open = TRUE)
  count <- function(flag) { total <- c(0, cumsum(flag)); total[until + 1] - total[from + 1] }
  set(flights, rows, 'bad_reports', count(reports$bad))
  set(flights, rows, 'usable_reports', count(reports$usable))
}
flights[, exposed := far & !is.na(bad_reports) & bad_reports > 0]
flights[, unknown := far & !exposed & (is.na(usable_reports) | usable_reports == 0)]

# ---- 3. one row per airport and hour --------------------------------------------------------------------------------
flights[, hour_key := floor(scheduled_utc / HOUR)]
flights[, missing := !arrived | arrived_utc >= (hour_key + 1) * HOUR]
by_hour <- flights[, .(flights_n = .N, missing_n = sum(missing), far_n = sum(far), exposed_n = sum(exposed), unknown_n = sum(unknown)),
                   by = .(airport, hour_key)]
calendar <- as.data.table(readRDS(file.path(PANELS, sprintf('flight_hours_%s.rds', yr))))[, .(airport, hour_key, scheduled_n)]
hours <- merge(calendar, by_hour, by = c('airport', 'hour_key'), all.x = TRUE)
for (v in c('flights_n', 'missing_n', 'far_n', 'exposed_n', 'unknown_n')) set(hours, which(is.na(hours[[v]])), v, 0L)   # no flight in the hour: counts of zero

stopifnot(hours[, all(flights_n == scheduled_n)], hours[, all(exposed_n + unknown_n <= far_n & far_n <= flights_n & missing_n <= flights_n)])
hours[, scheduled_n := NULL]
saveRDS(hours, file.path(PANELS, sprintf('far_weather_%s.rds', yr)))

say('FAR_WEATHER_COMPLETE', yr, '| far flights', flights[, sum(far)], 'of', nrow(flights), '| exposed', flights[, sum(exposed)], '| unknown', flights[, sum(unknown)])
print(hours[, .(hours = .N, flights = round(mean(flights_n), 2), missing = round(mean(missing_n), 2), far = round(mean(far_n), 2),
                exposed = round(mean(exposed_n), 3), unknown = round(mean(unknown_n), 3), hours_exposed_pct = round(100 * mean(exposed_n > 0), 1)), by = airport])
