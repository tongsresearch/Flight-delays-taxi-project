# 13_next_pickup_regions.R — a finer map of where the next pickup is: taxi zone, borough, part of Manhattan.
#   Rscript 2_code/build/13_next_pickup_regions.R 2011
#
# In : <DATA>/<year>/events/         airport drop-off events (step 8): the next trip and its class
#      <DATA>/<year>/trip_table/     pickup coordinates of every trip
#      <PANELS>/event_panel_<year>.rds   the events of the sample (step 9)
#      1_raw_data/taxi_zones.geojson        the taxi zones of New York City (263 polygons, 260 zones), each with its borough
# Out: <PANELS>/next_pickup_regions_<year>.rds   one row per event of the sample:
#        event_id
#        region_60     the class of the next pickup within 60 minutes (rule D3), with two classes split:
#          manhattan  ->  manhattan_south (below 59th Street) | manhattan_middle (59th to 110th) | manhattan_north
#          elsewhere  ->  queens | brooklyn | bronx | staten_island | outside_city (no zone, or Newark airport)
#          same, other_airport, none, unlocated are kept as they are
#        borough_720   the borough of the taxi zone of the next pickup within twelve hours (rule Z1); missing if
#                      there is no located pickup within twelve hours or it lies in no zone. The analysis reads
#                      this column (Tables 5 and 9: the next pickup in the five boroughs outside both airports).
#      <PANELS>/next_pickup_zones_<year>.rds     airport | locationid | pickups: the next pickup within twelve
#          hours, counted by taxi zone, every zone listed (a count, so zero where there is none)
#
# Rules (Part I of the manual):
#   Z1  The zone of a pickup is the taxi zone that contains its coordinates. A point in no zone is outside the city.
#   Z2  Manhattan is cut along its streets at 59th Street and at 110th Street (the two ends of Central Park).
source('2_code/config.R')
suppressPackageStartupMessages(library(sf))
yr  <- year_arg()
con <- open_db()

# ---- 1. coordinates of the next pickup of every event that has a located one within twelve hours ---------------------
LOCATED <- c('same', 'manhattan', 'other_airport', 'elsewhere')
sample_ids <- as.data.table(readRDS(file.path(PANELS, sprintf('event_panel_%s.rds', yr))))[, .(event_id, airport)]
next_pickups <- rbindlist(lapply(seq_len(STAGING_BUCKETS) - 1L, function(g) query(con, "
  SELECT e.event_id, e.place_60, e.place_720, t.pickup_longitude AS lon, t.pickup_latitude AS lat
  FROM read_parquet('{events}') e
  LEFT JOIN read_parquet('{trips}') t ON t.trip_id = e.next_trip_id",
  events = year_dir(yr, 'events', sprintf('group_%02d.parquet', g)),
  trips  = year_dir(yr, 'trip_table', sprintf('group_%02d.parquet', g)))))
dbDisconnect(con, shutdown = TRUE)
events <- merge(sample_ids, next_pickups, by = 'event_id')
stopifnot(nrow(events) == nrow(sample_ids),                                   # every event of the sample was found
          events[place_720 %chin% LOCATED, !anyNA(lon) & !anyNA(lat)])        # a located pickup has coordinates

# ---- 2. Z1: the taxi zone and the borough of each point ---------------------------------------------------------------
sf_use_s2(FALSE)                                                              # plain geometry on longitude and latitude, as in step 4
zones  <- st_read(file.path(RAW, 'taxi_zones.geojson'), quiet = TRUE)
zones$locationid <- as.integer(zones$locationid)
points <- unique(events[place_720 %chin% LOCATED, .(lon, lat)])
hits   <- suppressMessages(st_intersects(st_as_sf(points, coords = c('lon', 'lat'), crs = st_crs(zones)), zones))
first  <- vapply(hits, function(h) if (length(h)) h[1] else NA_integer_, integer(1))    # a point on a border: the first zone listed
points[, `:=`(locationid = zones$locationid[first], borough = zones$borough[first])]
say('distinct points', nrow(points), '| in no zone', points[, sum(is.na(locationid))], '| on a border of two zones', sum(lengths(hits) > 1))
events[points, on = .(lon, lat), `:=`(locationid = i.locationid, borough = i.borough)]

# ---- 3. Z2: south, middle and north Manhattan ---------------------------------------------------------------------------
# Manhattan's streets run across the island and its avenues 29 degrees east of north. "uptown" is the distance of a
# point along the avenues, in metres from Columbus Circle (59th Street and Eighth Avenue).
GRID_ANGLE <- 29 * pi / 180
COLUMBUS_CIRCLE <- c(lon = -73.98189, lat = 40.76806)
uptown <- function(lon, lat) {
  east  <- (lon - COLUMBUS_CIRCLE[['lon']]) * 111320 * cos(COLUMBUS_CIRCLE[['lat']] * pi / 180)
  north <- (lat - COLUMBUS_CIRCLE[['lat']]) * 110540
  east * sin(GRID_ANGLE) + north * cos(GRID_ANGLE)
}
STREET_59  <- 0
STREET_110 <- uptown(-73.95806, 40.80056)                                      # 110th Street and Eighth Avenue
# Check: the other end of each street (at Fifth Avenue) lies at the same distance, within 30 metres.
stopifnot(abs(uptown(-73.97306, 40.76444) - STREET_59) < 30, abs(uptown(-73.94940, 40.79690) - STREET_110) < 30)

# ---- 4. the region of the next pickup within 60 minutes ----------------------------------------------------------------
BOROUGH <- c(Queens = 'queens', Brooklyn = 'brooklyn', Bronx = 'bronx', 'Staten Island' = 'staten_island')
events[, region_60 := fcase(
  place_60 == 'manhattan' & uptown(lon, lat) <  STREET_59,  'manhattan_south',
  place_60 == 'manhattan' & uptown(lon, lat) <  STREET_110, 'manhattan_middle',
  place_60 == 'manhattan',                                  'manhattan_north',
  place_60 == 'elsewhere' & borough %chin% names(BOROUGH),  BOROUGH[borough],
  place_60 == 'elsewhere',                                  'outside_city',
  default = place_60)]
stopifnot(!anyNA(events$region_60),
          events[place_60 == 'manhattan', all(borough == 'Manhattan')],        # step 4 and this step agree on Manhattan
          events[place_60 == 'elsewhere', !any(borough %in% 'Manhattan')])
saveRDS(events[, .(event_id, region_60, borough_720 = borough)], file.path(PANELS, sprintf('next_pickup_regions_%s.rds', yr)))

# ---- 5. the next pickup within twelve hours, counted by taxi zone -------------------------------------------------------
counts <- CJ(airport = AIRPORTS, locationid = sort(unique(zones$locationid)))
counts[events[place_720 %chin% LOCATED & !is.na(locationid), .(pickups = .N), by = .(airport, locationid)],
       on = .(airport, locationid), pickups := i.pickups]
counts[is.na(pickups), pickups := 0L]
saveRDS(counts, file.path(PANELS, sprintf('next_pickup_zones_%s.rds', yr)))

say('NEXT_PICKUP_REGIONS_COMPLETE', yr, '| events', nrow(events))
print(events[, .(events = .N), by = .(airport, region_60)][, share := round(100 * events / sum(events), 2), by = airport][order(airport, -events)])
print(events[place_720 %chin% LOCATED, .(located_within_12h = .N, in_a_zone = sum(!is.na(locationid))), by = airport])
