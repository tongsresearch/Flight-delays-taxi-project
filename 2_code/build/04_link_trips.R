# 04_link_trips.R — is each driver's order of trips believable, where is each trip, and how long until the next one?
#   Rscript 2_code/build/04_link_trips.R 2011
#
# In : <DATA>/<year>/trips/           every trip, marked (step 3)
#      1_raw_data/taxi_zones.geojson         the taxi zones of New York City
# Out: <DATA>/<year>/linked_trips/    the same rows in the same order, with new columns:
#        pickup_place, dropoff_place  JFK | LGA | MAN (Manhattan) | OTHER; missing if the coordinates are missing
#                                     or outside the New York region
#        overlaps_own_trip            starts before an earlier trip of the driver has ended, or ends after the next starts
#        vehicle_conflict             overlaps a trip of another driver in the same vehicle
#        sequence_ok                  none of same_pickup_time, overlaps_own_trip, vehicle_conflict
#        minutes_to_next              from this drop-off to the driver's next pickup
#        next_pickup_place            the pickup_place of the driver's next trip
# No row is dropped. A trip that is not sequence_ok keeps its position in the driver's order.
source('2_code/config.R')
suppressPackageStartupMessages(library(sf))
sf_use_s2(FALSE)
yr    <- year_arg()
trips <- year_dir(yr, 'trips')
out   <- year_dir(yr, 'linked_trips')
unlink(out, recursive = TRUE)
dir.create(out)
con <- open_db()

# ---- 1. two drivers in one vehicle at the same time ------------------------------------------------------------
# Trip a starts no later than trip b; they conflict if b starts before a ends. Trips longer than LONGEST are not
# compared, so b's pickup is in the same LONGEST-wide time slot as a's (step 0) or in the next one (step 1).
LONGEST         <- 3 * HOUR
VEHICLE_BUCKETS <- 8L
PAIRS <- "
  SELECT a.trip_id AS trip_a, b.trip_id AS trip_b
  FROM vehicle_trips a JOIN vehicle_trips b ON b.vehicle_id = a.vehicle_id AND b.slot = a.slot + {step}
  WHERE a.driver_id <> b.driver_id AND a.pickup <= b.pickup AND b.pickup < a.dropoff"

run(con, 'CREATE TABLE conflicts (trip_id VARCHAR)')
for (bucket in seq_len(VEHICLE_BUCKETS) - 1L) {
  run(con, "
    CREATE OR REPLACE TABLE vehicle_trips AS
    SELECT trip_id, vehicle_id, driver_id, pickup_utc_s AS pickup, dropoff_utc_s AS dropoff,
           CAST(floor(pickup_utc_s / {longest}) AS BIGINT) AS slot
    FROM read_parquet('{trips}/*.parquet')
    WHERE time_ok AND dropoff_utc_s - pickup_utc_s <= {longest} AND hash(vehicle_id) % {buckets} = {bucket}",
    trips = trips, longest = LONGEST, buckets = VEHICLE_BUCKETS, bucket = bucket)
  run(con, "
    INSERT INTO conflicts
    WITH pairs AS ({same_slot} UNION ALL {next_slot})
    SELECT DISTINCT trip_id FROM (SELECT trip_a AS trip_id FROM pairs UNION ALL SELECT trip_b FROM pairs)",
    same_slot = fill(PAIRS, step = 0L), next_slot = fill(PAIRS, step = 1L))
}
run(con, 'DROP TABLE vehicle_trips')
conflicts <- query(con, 'SELECT count(*) AS n FROM conflicts')$n
say(yr, 'trips in a vehicle conflict', conflicts)

# ---- 2. places: the two airport taxi zones and Manhattan ------------------------------------------------------
zones  <- st_read(file.path(RAW, 'taxi_zones.geojson'), quiet = TRUE)
PLACES <- list(JFK = st_geometry(zones[zones$locationid == 132, ]),
               LGA = st_geometry(zones[zones$locationid == 138, ]),
               MAN = st_union(st_geometry(zones[zones$borough == 'Manhattan', ])))
REGION <- c(west = -75, east = -71, south = 39, north = 42)      # coordinates outside this box are not a place

place_of <- function(lon, lat) {
  in_region <- !is.na(lon) & lon >= REGION['west'] & lon <= REGION['east'] & lat >= REGION['south'] & lat <= REGION['north']
  place <- ifelse(in_region, 'OTHER', NA_character_)
  for (name in names(PLACES)) {
    box  <- st_bbox(PLACES[[name]])                              # only points inside the polygon's box are tested
    near <- which(in_region & lon >= box['xmin'] & lon <= box['xmax'] & lat >= box['ymin'] & lat <= box['ymax'])
    if (!length(near)) next
    points <- st_as_sf(data.frame(x = lon[near], y = lat[near]), coords = c('x', 'y'), crs = st_crs(zones))
    inside <- lengths(suppressMessages(st_intersects(points, PLACES[[name]]))) > 0
    place[near[inside]] <- name
  }
  place
}

# ---- 3. one group of drivers ------------------------------------------------------------------------------------
link_group <- function(group) {
  name <- sprintf('group_%02d.parquet', group)
  file <- file.path(out, name)

  located <- query(con, "
    SELECT trip_id, pickup_longitude, pickup_latitude, dropoff_longitude, dropoff_latitude
    FROM read_parquet('{trips}/{name}')", trips = trips, name = name)
  located[, pickup_place  := place_of(pickup_longitude, pickup_latitude)]
  located[, dropoff_place := place_of(dropoff_longitude, dropoff_latitude)]
  duckdb_register(con, 'places', located[, .(trip_id, pickup_place, dropoff_place)])

  run(con, "
    COPY (
      WITH placed AS (
        SELECT t.*, p.pickup_place, p.dropoff_place, c.trip_id IS NOT NULL AS vehicle_conflict
        FROM read_parquet('{trips}/{name}') t
        JOIN places p USING (trip_id)
        LEFT JOIN conflicts c USING (trip_id)),
      linked AS (
        SELECT *,
               coalesce(pickup_utc_s < max(dropoff_utc_s) OVER earlier_trips, false)
                 OR coalesce(lead(pickup_utc_s) OVER in_order < dropoff_utc_s, false) AS overlaps_own_trip,
               (lead(pickup_utc_s) OVER in_order - dropoff_utc_s) / 60                AS minutes_to_next,
               lead(pickup_place) OVER in_order                                       AS next_pickup_place
        FROM placed
        WINDOW in_order      AS (PARTITION BY driver_id ORDER BY trip_number),
               earlier_trips AS (PARTITION BY driver_id ORDER BY trip_number ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING))
      SELECT *, NOT (same_pickup_time OR overlaps_own_trip OR vehicle_conflict) AS sequence_ok
      FROM linked
      ORDER BY driver_id, trip_number)
    TO '{file}' (FORMAT PARQUET, COMPRESSION ZSTD)",
    trips = trips, name = name, file = file)
  duckdb_unregister(con, 'places')
  if (group %% 16L == 15L) say(yr, 'groups done', group + 1L)

  query(con, "
    SELECT count(*)                                            AS trips,
           count(*) FILTER (WHERE same_pickup_time)            AS same_pickup_time,
           count(*) FILTER (WHERE overlaps_own_trip)           AS overlaps_own_trip,
           count(*) FILTER (WHERE vehicle_conflict)            AS vehicle_conflict,
           count(*) FILTER (WHERE NOT sequence_ok)             AS sequence_not_ok,
           count(*) FILTER (WHERE pickup_place IS NULL)        AS pickup_place_missing,
           count(*) FILTER (WHERE dropoff_place IS NULL)       AS dropoff_place_missing,
           count(*) FILTER (WHERE dropoff_place = 'JFK')       AS dropoff_jfk,
           count(*) FILTER (WHERE dropoff_place = 'LGA')       AS dropoff_lga,
           count(*) FILTER (WHERE dropoff_place = 'MAN')       AS dropoff_manhattan,
           count(*) FILTER (WHERE dropoff_place = 'OTHER')     AS dropoff_other,
           count(*) FILTER (WHERE next_trip_id IS NOT NULL AND minutes_to_next IS NULL) AS gap_missing
    FROM read_parquet('{file}')", file = file)
}

counts <- rbindlist(lapply(seq_len(STAGING_BUCKETS) - 1L, link_group))[, lapply(.SD, sum)]
dbDisconnect(con, shutdown = TRUE)

# Checks: no row was lost, every trip in a vehicle conflict was found again, every drop-off has one place or none.
before <- fread(year_dir(yr, 'trips_counts.csv'))
stopifnot(counts$trips == before$trips,
          counts$same_pickup_time == fread(year_dir(yr, 'driver_trips_counts.csv'))$same_pickup_time,
          counts$vehicle_conflict == conflicts,
          counts$dropoff_place_missing >= before$dropoff_place_missing,
          counts[, dropoff_jfk + dropoff_lga + dropoff_manhattan + dropoff_other + dropoff_place_missing] == counts$trips)
fwrite(counts, year_dir(yr, 'linked_trips_counts.csv'))
say('LINKED_TRIPS_COMPLETE', yr, 'trips', counts$trips, 'sequence not ok', counts$sequence_not_ok,
    'JFK drop-offs', counts$dropoff_jfk, 'LGA drop-offs', counts$dropoff_lga)
