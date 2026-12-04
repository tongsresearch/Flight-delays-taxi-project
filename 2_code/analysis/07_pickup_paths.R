# 07_pickup_paths.R — Section 5.3 (Receipts by the location of the next pickup): Table 5.
#   Rscript 2_code/analysis/07_pickup_paths.R 2011        estimate
#   Rscript 2_code/analysis/07_pickup_paths.R exhibits    Table 5
#
# In : <PANELS>/event_panel_<year>.rds, next_pickup_regions_<year>.rds
# Out: <RESULTS>/path_receipts_<year>.csv
#      3_results/tables/pathincome.tex
#
# The drop-offs with complete twelve-hour receipts whose next pickup within twelve hours is at the airport of the
# drop-off ("same") or in the five boroughs outside both airports ("city"). Equation (2) is estimated for the two
# paths together (estimate_paths in functions.R): citywide receipts over two and over twelve hours, the delay slope
# of each path and the difference between them. The path is observed after the delay and can itself respond to it.
source('2_code/config.R')
source('2_code/analysis/functions.R')
task <- task_arg()

if (task != 'exhibits') {
  yr     <- task
  cohort <- add_pickup_path(read_cohort(yr), yr)
  d <- cohort[!is.na(path)]
  rm(cohort); gc()
  REPORTED <- list(same = c('same:delay10' = 1), city = c('city:delay10' = 1), difference = c('same:delay10' = 1, 'city:delay10' = -1))
  results <- rbindlist(lapply(c('receipts_2', 'receipts_12'), function(y) estimate_paths(d, y, EXPOSURE, REPORTED)))
  stopifnot(uniqueN(results$n) == 1L)
  save_results(results, 'path_receipts', yr)
  say('PICKUP_PATHS_COMPLETE', yr, '| same airport', results$same_n[1], '| city', results$city_n[1])
  options(width = 200)
  print(results[, .(outcome, term, estimate = sprintf('%.3f%s (%.3f)', estimate, stars, se), same_mean = round(same_mean, 2), city_mean = round(city_mean, 2), within_r2 = round(within_r2, 5))])
}

if (task == 'exhibits') {
  r <- read_results('path_receipts')
  HORIZONS <- c(receipts_2 = 'First two hours', receipts_12 = 'Twelve hours')
  PATHS <- c('same', 'city', 'difference')
  means  <- function(y) { x <- r[outcome == y][1]; tex_row(HORIZONS[[y]], fmt(c(x$same_mean, x$city_mean, x$same_mean - x$city_mean), 2)) }
  slopes <- function(y) { x <- r[outcome == y][match(PATHS, term)]
    est_rows(HORIZONS[[y]], lapply(PATHS, function(which_path) x[term == which_path])) }   # not `p`: x has a column of that name
  r2 <- vapply(names(HORIZONS), function(y) fit_r2(r[outcome == y]), character(1))
  write_table('pathincome', 'Receipts from all pickup locations by where the next passenger boarded, 2011', plain_columns(3),
    header = tex_row('Receipts (USD)', 'Same airport', 'City', 'Difference'),
    body = c(panel_title(4, 'A. Mean per drop-off'), means('receipts_2'), means('receipts_12'),
             panel_title(4, 'B. Change per ten additional minutes of mean delay'), slopes('receipts_2'), slopes('receipts_12'),
             '\\midrule', tex_row('Observations (drop-offs)', int(r$same_n[1]), int(r$city_n[1]), '')),
    notes = paste(NOTE_COHORT,
                  'Same airport: the driver\'s next pickup, within twelve hours, is at the airport of the drop-off. City: it is in the five boroughs outside both airports. Other drop-offs are not in the table.',
                  'Receipts start at the original drop-off and include fares and recorded tips from all pickups in the window, wherever they start.',
                  'Panel A gives raw means on the Panel B samples. Panel B gives slopes per ten additional minutes of mean arrival delay.',
                  'The two paths are estimated together with the fixed effects and controls of the driver drop-off regression, every slope and fixed effect specific to the path, and use the same airport weights from the pooled estimation sample.',
                  'Difference is the same-airport entry less the city entry; in Panel B its standard error uses the joint covariance of the two slopes.',
                  sprintf('The sample covers %s drivers and %s dates. $R^2$, which includes the fixed effects, is %s at two hours and %s at twelve hours.', int(r$drivers[1]), int(r$dates[1]), r2[['receipts_2']], r2[['receipts_12']]),
                  NOTE_INFERENCE))
}
