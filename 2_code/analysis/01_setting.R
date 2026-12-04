# 01_setting.R — Section 2 (The setting): Figure 1, and the flight statistics quoted in Sections 2 and 3.1.
#   Rscript 2_code/analysis/01_setting.R 2011        counts; no regression
#   Rscript 2_code/analysis/01_setting.R exhibits    Figure 1
#
# In : <PANELS>/airport_hours_2011.rds, next_pickup_zones_2011.rds; <DATA>/2011/flights.rds; 1_raw_data/taxi_zones.geojson
# Out: <RESULTS>/setting_2011.csv             the flights scheduled into the sample hours: how many arrived, how late
#      <RESULTS>/next_pickup_zones_2011.csv   next pickups within twelve hours of a drop-off, by airport and taxi zone
#      3_results/figures/fig_next_pickup_zones.pdf  Figure 1
source('2_code/config.R')
source('2_code/analysis/functions.R')
task <- task_arg(years = MAIN_YEAR)

if (task != 'exhibits') {
  yr <- task
  hours   <- read_panel('airport_hours', yr)                       # the sample: one row per airport and clock hour
  flights <- as.data.table(readRDS(year_dir(yr, 'flights.rds')))   # one row per scheduled flight of the year
  flights[, hour_key := floor(scheduled_utc / HOUR)]
  scheduled <- flights[hours[, .(airport, hour_key)], on = .(airport, hour_key), nomatch = 0]   # flights scheduled into a sample hour
  late <- scheduled[arrived == TRUE, late_min]                     # minutes late at the gate; early and on time are zero
  per_hour <- scheduled[, .(cancelled = sum(cancelled)), by = .(airport, hour_key)]
  stopifnot(nrow(per_hour) == nrow(hours), all(late >= 0))
  item <- function(name, value, airport = 'Both') data.table(item = name, airport = airport, value = as.numeric(value))
  setting <- rbind(
    rbindlist(lapply(AIRPORTS, function(a) item('flights scheduled to arrive in the year', flights[airport == a, .N], a))),
    item('airport-hours in the sample', nrow(hours)),
    item('calendar hours in the sample', uniqueN(hours$hour_key)),
    item('flights scheduled into the sample hours', nrow(scheduled)),
    item('of them with a valid arrival', length(late)),
    item('valid arrivals on time or early (percent)', 100 * mean(late == 0)),
    item('median delay of the late arrivals (minutes)', median(late[late > 0])),
    item('valid arrivals more than 120 minutes late (percent)', 100 * mean(late > 120)),
    item('airport-hours with no cancelled flight (percent)', 100 * mean(per_hour$cancelled == 0)))
  # Figure 1: the taxi zone of the next pickup within twelve hours, for all eligible drop-offs (build step 13)
  zones <- read_panel('next_pickup_zones', yr)
  setting <- rbind(setting, zones[, .(item = 'next pickups within twelve hours that could be mapped', value = as.numeric(sum(pickups))), by = airport])
  save_results(setting, 'setting', yr)
  save_results(zones, 'next_pickup_zones', yr)
  say('SETTING_COMPLETE', yr)
  print(setting[, .(item, airport, value = round(value, 2))])
}

if (task == 'exhibits') {
  suppressPackageStartupMessages({ library(ggplot2); library(sf) })
  sf_use_s2(FALSE)
  zones  <- st_read(file.path(RAW, 'taxi_zones.geojson'), quiet = TRUE)
  zones$locationid <- as.integer(zones$locationid)
  counts <- read_results('next_pickup_zones')[, .(airport, locationid, pickups)]
  map    <- merge(zones[, 'locationid'], as.data.frame(counts), by = 'locationid')
  map$band <- cut(map$pickups, c(-1, 0, 9, 99, 999, 9999, 99999, Inf), labels = c('0', '1-9', '10-99', '100-999', '1,000-9,999', '10,000-99,999', '100,000 or more'))
  p <- ggplot(map) + geom_sf(aes(fill = band), colour = 'white', linewidth = .08) +
    geom_sf(data = map[map$locationid %in% c(132, 138), ], fill = NA, colour = 'black', linewidth = .4) +     # the two airport zones
    facet_wrap(~ airport, labeller = as_labeller(c(JFK = 'A. After a drop-off at JFK', LGA = 'B. After a drop-off at LaGuardia'))) +
    scale_fill_manual(values = c('#eeeeee', '#f6ebc5', '#dfce91', '#b7bb75', '#78a071', '#427f70', '#185367'), drop = FALSE) +
    labs(fill = 'Next pickups in the taxi zone') + theme_void(base_size = 10) +
    theme(legend.position = 'bottom', legend.title = element_text(size = 10), legend.key.size = grid::unit(.42, 'cm'),
          legend.margin = margin(0, 0, 0, 0), strip.text = element_text(hjust = 0, size = 10, margin = margin(b = 3)),
          plot.margin = margin(4, 6, 2, 4))
  save_figure(p, 'fig_next_pickup_zones', height = FIGURE_HEIGHT[['two panels']])
}
