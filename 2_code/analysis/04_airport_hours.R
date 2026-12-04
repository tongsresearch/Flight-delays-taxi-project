# 04_airport_hours.R — Section 4 (The delayed hour at the taxi stand): Table 2 and Figure 2.
#   Rscript 2_code/analysis/04_airport_hours.R 2011        estimate
#   Rscript 2_code/analysis/04_airport_hours.R exhibits    Table 2, Figure 2
#
# In : <PANELS>/airport_hours_<year>.rds, flight_hours_<year>.rds
# Out: <RESULTS>/airport_hours_<year>.csv
#      3_results/tables/airport.tex, 3_results/figures/fig_airport_hours.pdf
#
# Every regression is equation (1) (see functions.R): the outcome of airport a in clock hour t on the delay and the
# cancelled or diverted share of the flights scheduled in each hour t-k, k = -3 .. 12.
#   outcomes  taxi pickups at the airport; domestic flights that reached the gate (landings); receipts of the pickups
#             (dollars); mean recorded tip per card trip (dollars; Supplementary Table S5)
# Reported for both exposures (the cancelled share is in Table 7, script 09): each k, and the sums
#   hours before | scheduled hour | hour 1 after | hours 2-5 after | hours 6-12 after | whole window.
# For the tip, which is per trip: the scheduled hour, hour 1, and the MEAN of hours 2 to 5 (a sum over hours of a
# per-trip change has no meaning).
source('2_code/config.R')
source('2_code/analysis/functions.R')
task <- task_arg()

if (task != 'exhibits') {
  yr    <- task
  hours <- read_panel('airport_hours', yr)
  add_hours_around(hours, yr, K_SET)
  windows <- list('hours before, summed' = K_SET[K_SET < 0], 'scheduled hour' = 0, 'hour 1 after' = 1, 'hours 2-5 after' = 2:5,
                  'hours 6-12 after' = K_SET[K_SET >= 6], 'whole window' = K_SET)
  each_hour <- setNames(as.list(K_SET), sprintf('k = %d', K_SET))
  terms <- function(v) { out <- lapply(c(windows, each_hour), function(ks) around(v, ks)); setNames(out, paste(v, names(out), sep = ' | ')) }
  terms_per_trip <- function(v) setNames(list(around(v, 0), around(v, 1), setNames(rep(1 / 4, 4), around(v, 2:5))),
                                         paste(v, c('scheduled hour', 'hour 1 after', 'hours 2-5 after'), sep = ' | '))
  results <- rbind(
    rbindlist(lapply(c('pickups', 'landings', 'receipts'), function(y) estimate_hours(hours, y, hours_around(K_SET), c(terms('delay10'), terms('cancel10'))))),
    estimate_hours(hours, 'tip_dollars', hours_around(K_SET), c(terms_per_trip('delay10'), terms_per_trip('cancel10'))))
  results[, c('shock', 'term') := tstrsplit(term, ' | ', fixed = TRUE)]
  save_results(results, 'airport_hours', yr)

  say('AIRPORT_HOURS_COMPLETE', yr, '| airport-hours in the sample', nrow(hours))
  options(width = 250)
  show <- function(x) dcast(x[, .(outcome, term = factor(term, unique(term)), cell = sprintf('%.3f%s (%.3f)', estimate, stars, se))], term ~ outcome, value.var = 'cell')
  cat('\nDelay, per 10 minutes: sums over hours\n');           print(show(results[shock == 'delay10' & !grepl('^k =', term)]))
  cat('\nDelay, per 10 minutes: hour by hour\n');              print(show(results[shock == 'delay10' & grepl('^k =', term)]), nrows = 200)
  cat('\nCancelled or diverted share, per 10 pp: sums over hours\n'); print(show(results[shock == 'cancel10' & !grepl('^k =', term)]))
  print(results[term == 'scheduled hour' & shock == 'delay10', .(outcome, n, mean_y = round(mean_y, 2), df, within_r2 = round(within_r2, 5))])
}

if (task == 'exhibits') {
  delay <- read_results('airport_hours')[shock == 'delay10']
  OUTCOMES <- c('pickups', 'landings', 'receipts')
  per_outcome <- function(window) lapply(OUTCOMES, function(y) delay[outcome == y & term == window])
  write_table('airport', 'Airport activity around the scheduled arrival hour, 2011', plain_columns(3),
    header = tex_row('Hours', 'Taxi pickups', 'Domestic arrivals', 'Receipts (USD)'),
    body = c(est_rows('Hours $-3$ to $-1$, sum', per_outcome('hours before, summed')),
             est_rows('Scheduled hour', per_outcome('scheduled hour')),
             est_rows('Hour 1 after', per_outcome('hour 1 after')),
             est_rows('Hours 2--5 after, sum', per_outcome('hours 2-5 after')),
             est_rows('Hours 6--12 after, sum', per_outcome('hours 6-12 after')),
             '\\midrule',
             tex_row('Observations (airport-hours)', vapply(OUTCOMES, function(y) int(delay[outcome == y & term == 'scheduled hour', n]), character(1))),
             tex_row('$R^2$', vapply(OUTCOMES, function(y) fit_r2(delay[outcome == y]), character(1)))),
    notes = paste('One observation is an airport in a clock hour. Columns count taxi pickups and reporting domestic flights reaching the gate, and sum fares plus recorded tips from the airport pickups with usable amounts (USD).',
                  'Each entry is the change per ten additional minutes of mean delay in the scheduled arrival hour, averaged equally across JFK and LaGuardia. Multi-hour rows sum hourly coefficients.',
                  'Delay and cancelled or diverted flight shares enter jointly from hours $-3$ through $+12$, with indicators for undefined adjacent-hour measures.',
                  NOTE_SPEC_HOUR, 'Controls are scheduled arrivals, wind, visibility and temperature in levels and squares, precipitation and a missing-precipitation indicator.',
                  NOTE_R2, NOTE_INFERENCE_HOUR))

  # Figure 2: pickups and landings hour by hour, each as a percentage of its mean over the estimation sample.
  # Intervals are 95 percent: estimate +/- t(df) x standard error.
  suppressPackageStartupMessages(library(ggplot2))
  d <- delay[outcome %chin% c('pickups', 'landings') & startsWith(term, 'k = ')]
  d[, `:=`(low = estimate - qt(.975, df) * se, high = estimate + qt(.975, df) * se, hour = as.integer(sub('k = ', '', term)))]
  d <- d[hour %in% K_SET][order(outcome, hour)]
  stopifnot(nrow(d) == 2L * length(K_SET), !anyDuplicated(d[, .(outcome, hour)]), all(d$mean_y > 0))
  for (v in c('estimate', 'low', 'high')) set(d, j = v, value = 100 * d[[v]] / d$mean_y)
  SERIES <- c('Taxi pickups', 'Domestic arrivals')
  d[, series := factor(outcome, c('pickups', 'landings'), SERIES)]
  offset <- position_dodge(width = .18)
  p <- ggplot(d, aes(hour, estimate, colour = series, shape = series, linetype = series)) +
    geom_hline(yintercept = 0, colour = 'grey45', linewidth = .35) +
    geom_vline(xintercept = 0, colour = 'grey40', linewidth = .4, linetype = 'dotted') +
    geom_line(position = offset, linewidth = .7) +
    geom_errorbar(aes(ymin = low, ymax = high), position = offset, width = .12, linewidth = .4, linetype = 'solid', show.legend = FALSE) +
    geom_point(position = offset, size = 2) +
    series_scales(SERIES) +
    scale_x_continuous(breaks = K_SET) +
    scale_y_continuous(labels = function(x) paste0(x, '%')) +
    labs(x = 'Hours relative to scheduled arrival', y = 'Change relative to the hourly mean') +
    theme_paper()
  save_figure(p, 'fig_airport_hours', height = FIGURE_HEIGHT[['one panel']])
  say('means of the estimation sample:',
      paste(sprintf('%s %.2f', c('pickups', 'landings'), c(delay[outcome == 'pickups', mean_y[1]], delay[outcome == 'landings', mean_y[1]])), collapse = ', '))
}
