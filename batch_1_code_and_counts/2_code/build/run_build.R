# run_build.R — the whole build for one year, step by step, in order.
#   Rscript 2_code/build/run_build.R 2011        every step, from the TLC zip file
#   Rscript 2_code/build/run_build.R 2011 2      from step 2 on (the import of step 1 is kept)
#
# Each step is one script. Its output is written to 3_results/logs/<script>_<year>.log. The run stops at the first
# step that fails; every script ends with checks that make it fail if a count does not agree.
source('2_code/config.R')
yr    <- year_arg()
first <- as.integer(commandArgs(TRUE)[2])
if (is.na(first)) first <- 1L

STEPS <- c('01_import', '02_driver_trips', '03_mark_trips', '04_link_trips', '05_screen_trips',
           '06_screen_amounts', '07_flights', '08_events', '09_event_panel', '10_labour', '11_airport_hours',
           if (yr == '2011') '12_far_weather',       # the station weather reports exist for 2011 only
           '13_next_pickup_regions')
dir.create('3_results/logs', recursive = TRUE, showWarnings = FALSE)

for (step in STEPS[seq_along(STEPS) >= first]) {
  log <- file.path('3_results/logs', sprintf('%s_%s.log', step, yr))
  say(yr, step, 'started')
  status <- system2('Rscript', c(file.path('2_code', 'build', paste0(step, '.R')), yr), stdout = log, stderr = log)
  if (status != 0) stop(step, ' failed for ', yr, '; see ', log)
}
say('BUILD_COMPLETE', yr)
