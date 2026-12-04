# 08_long_delays.R — Section 5.4 (Long delays): Table 6, Figure 4, and the share of drop-offs without a pickup
#                    quoted in the text.
#   Rscript 2_code/analysis/08_long_delays.R 2011        estimate
#   Rscript 2_code/analysis/08_long_delays.R exhibits    Table 6, Figure 4
#
# In : <PANELS>/event_panel_<year>.rds
# Out: <RESULTS>/delay_bins_<year>.csv            equation (1) with delay in bins
#      <RESULTS>/delay_bin_shares_<year>.csv      drop-offs in each bin
#      <RESULTS>/severe_delay_paths_2011.csv      Figure 4
#      3_results/tables/bins.tex, 3_results/figures/fig_severe_delay_paths.pdf
#
# In equation (1) (see functions.R) the delay term is replaced by indicators of the mean delay of the hour: 5-15,
# 15-30, 30-60, 60 minutes or more; under 5 minutes is the reference. Drop-offs with complete twelve-hour receipts.
#   Outcomes of Table 6: next pickup at the same airport within 60 minutes (0 or 100); minutes to the next pickup
#   (720 if there is none within twelve hours, missing if the next record is not located); receipts over two and
#   over twelve hours.
#   In the text: no pickup within twelve hours (0 or 100), on the drop-offs with a known time to the next pickup.
#   The time to the next pickup equals 7.2 x this indicator plus the minutes to a pickup that does come.
# Figure 4 (2011): drop-offs in hours with 60 minutes of mean delay or more. Mean receipts in each hour after the
# drop-off and cumulated, for the drivers whose next pickup within twelve hours is at the same airport and for those
# whose next pickup is anywhere else. Raw means; no regression.
source('2_code/config.R')
source('2_code/analysis/functions.R')
task <- task_arg()

if (task != 'exhibits') {
  yr     <- task
  cohort <- add_delay_bins(read_cohort(yr))

  shares <- rbind(cohort[10 * delay10 < 5, .(bin = 'delay_under_5', events = .N, mean_delay_min = 10 * mean(delay10))],
                  rbindlist(lapply(DELAY_BINS, function(b) cohort[get(b) == 1, .(bin = b, events = .N, mean_delay_min = 10 * mean(delay10))])))
  shares[, share := events / sum(events)]
  stopifnot(sum(shares$events) == nrow(cohort))
  save_results(shares, 'delay_bin_shares', yr)

  stopifnot(cohort[!is.na(wait_minutes) & place_720 == 'none', all(wait_minutes == 720)])
  cohort[, none_12 := fifelse(is.na(wait_minutes), NA_real_, 100 * as.numeric(place_720 == 'none'))]
  by_bin  <- function(y) estimate_event(cohort, y, 'bins', regressors = c(DELAY_BINS, 'cancel10'))
  results <- rbindlist(lapply(c('next_same', 'wait_minutes', 'receipts_2', 'receipts_12', 'none_12'), by_bin))
  save_results(results, 'delay_bins', yr)

  say('LONG_DELAYS_COMPLETE', yr)
  options(width = 220)
  print(shares)
  cat('\nDelay in bins, reference under 5 minutes\n')
  print(dcast(results[term != 'cancel10', .(term = factor(term, DELAY_BINS), outcome = factor(outcome, unique(outcome)), scope, cell = sprintf('%.3f%s (%.3f)', estimate, stars, se))],
              scope + term ~ outcome, value.var = 'cell'))
  print(results[term == DELAY_BINS[1] & scope == 'Both', .(outcome, n, mean_y = round(mean_y, 2), within_r2 = round(within_r2, 5))])

  if (yr == MAIN_YEAR) {
    severe   <- cohort[10 * delay10 >= 60]
    eligible <- nrow(severe)
    severe   <- severe[place_720 %chin% c('same', 'other_airport', 'manhattan', 'elsewhere')]      # a located next pickup within twelve hours
    severe[, path := ifelse(place_720 == 'same', 'Same airport', 'Outside original airport')]
    series <- rbindlist(lapply(1:12, function(h) {
      current <- paste0('receipts_', h)
      before  <- if (h == 1) rep(0, nrow(severe)) else severe[[paste0('receipts_', h - 1)]]
      severe[, increment := get(current) - before]
      severe[, .(hour = h, n = .N, drivers = uniqueN(driver_id), eligible = eligible, hourly = mean(increment), cumulative = mean(get(current))), by = path]
    }))
    stopifnot(series[, max(abs(cumsum(hourly) - cumulative)), by = path][, all(V1 < 1e-7)])
    save_results(series, 'severe_delay_paths', yr)
    cat('\nFigure 4. Mean receipts after a drop-off in an hour with 60 minutes of mean delay or more\n')
    print(series[, .(path, hour, n, hourly = round(hourly, 2), cumulative = round(cumulative, 2))], nrows = 30)
  }
}

if (task == 'exhibits') {
  # The outcomes, rows and layout are in write_bins_table (functions.R): script S2 writes the same table for 2012.
  write_bins_table('bins', MAIN_YEAR,
    notes = paste(NOTE_COHORT,
                  'Each row compares the indicated airport-hour mean arrival delay with the reference group below five minutes. Finite upper endpoints are excluded.',
                  'Outcomes follow the driver from drop-off. The first column measures the probability of a same-airport next pickup within sixty minutes in percentage points.',
                  'Time to pickup includes travel outside the airport. It takes the value 720 minutes when no next trip starts within twelve hours and is missing when the next record is unlocated.',
                  'Receipts sum fare plus recorded tips over the first two or twelve hours.',
                  'Entries are pooled coefficients, which average the two airport coefficients using the airports\' shares of estimation events.', NOTE_SPEC_EVENT, NOTE_CONTROLS,
                  NOTE_R2, NOTE_INFERENCE))

  suppressPackageStartupMessages(library(ggplot2))
  series <- read_results('severe_delay_paths')
  SERIES <- c('Same airport' = 'Next pickup at the same airport', 'Outside original airport' = 'Next pickup elsewhere')
  long <- melt(series, id.vars = c('hour', 'path'), measure.vars = c('hourly', 'cumulative'))
  long[, panel := factor(variable, levels = c('hourly', 'cumulative'), labels = c('A. Hourly receipts', 'B. Cumulative receipts'))]
  long[, series := factor(path, names(SERIES), SERIES)]
  stopifnot(!anyNA(long$series))
  p <- ggplot(long, aes(hour, value, colour = series, shape = series, linetype = series)) +
    geom_line(linewidth = .7) + geom_point(size = 2) + facet_wrap(~ panel, ncol = 1, scales = 'free_y') +
    series_scales(unname(SERIES)) +
    scale_x_continuous(breaks = 1:12) + expand_limits(y = 0) +
    labs(x = 'Hours after the airport drop-off', y = 'Mean receipts per drop-off (USD)') +
    theme_paper()
  save_figure(p, 'fig_severe_delay_paths', height = FIGURE_HEIGHT[['two panels']])
}
