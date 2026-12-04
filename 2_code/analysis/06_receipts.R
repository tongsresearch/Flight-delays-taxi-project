# 06_receipts.R — Section 5.2 (Receipts by time and pickup location): Table 4, Figure 3, and the estimates quoted
#                 in the text of the section.
#   Rscript 2_code/analysis/06_receipts.R 2011        estimate
#   Rscript 2_code/analysis/06_receipts.R exhibits    Table 4, Figure 3
#
# In : <PANELS>/event_panel_<year>.rds, labour_<year>.rds
# Out: <RESULTS>/receipts_<year>.csv             panels A, B, C (Table 4) and D, E (text)
#      <RESULTS>/receipts_by_hour_2011.csv       Figure 3
#      3_results/tables/receipts.tex, 3_results/figures/fig_table4_receipts.pdf
#
# Every regression is equation (2) (see functions.R) on the drop-offs with complete twelve-hour receipts. Receipts
# are fare + recorded tip of the trips that start in the period, in dollars, wherever in the city they start.
#   A  by time:   the first two hours, hours 2 to 12, all twelve hours. The first two add up to the third.
#   B  by place:  two-hour receipts from trips picked up at the airport of the drop-off, and from trips picked up
#                 anywhere else. The two add up to two-hour receipts.
#   C  by margin: any trip in two hours (0 or 100); number of trips, given at least one; receipts per trip, given
#                 at least one.
#   D  recovery.  If a share q of the early loss were made up later, the delay slope of
#                   receipts in hours 2 to 12  +  q x receipts in the first two hours
#                 would be zero. The sum is formed drop-off by drop-off and regressed, for q = 1/2 and q = 1/3.
#                 Remaining shift: minutes from the drop-off to the end of the driver's shift (build step 10).
#   E  one drop-off per driver every twelve hours, so that no two twelve-hour windows of a driver overlap (2011).
#   Hour by hour (2011): receipts in each of the twelve hours, and cumulated to the end of each.
source('2_code/config.R')
source('2_code/analysis/functions.R')
task <- task_arg()

if (task != 'exhibits') {
  yr     <- task
  cohort <- read_cohort(yr)
  stopifnot(cohort[, all(abs(receipts_2 + receipts_late - receipts_12) < 1e-6)],
            cohort[, all(abs(receipts_2_same + receipts_2_outside - receipts_2) < 1e-6)])

  A <- rbindlist(lapply(c('receipts_2', 'receipts_late', 'receipts_12'), function(y) estimate_event(cohort, y, 'A')))
  B <- rbindlist(lapply(c('receipts_2_same', 'receipts_2_outside'),     function(y) estimate_event(cohort, y, 'B')))

  with_trip <- cohort[pickups_2 >= 1]
  with_trip[, receipts_per_trip := receipts_2 / pickups_2]
  C <- rbind(estimate_event(cohort,    'any_pickup_2',      'C'),
             estimate_event(with_trip, 'pickups_2',         'C'),
             estimate_event(with_trip, 'receipts_per_trip', 'C'))

  # Checks: the parts add up to the whole, slope by slope.
  slope <- function(results, y) results[outcome == y][order(term, scope), estimate]
  stopifnot(max(abs(slope(A, 'receipts_2') + slope(A, 'receipts_late') - slope(A, 'receipts_12'))) < 1e-8,
            max(abs(slope(B, 'receipts_2_same') + slope(B, 'receipts_2_outside') - slope(A, 'receipts_2'))) < 1e-8)

  # ---- D. recovery ----------------------------------------------------------------------------------------------------
  cohort[read_panel('labour', yr), on = 'event_id', remaining_shift := i.remaining_shift]
  stopifnot(!anyNA(cohort$remaining_shift))
  cohort[, `:=`(recoup_half = receipts_late + receipts_2 / 2, recoup_third = receipts_late + receipts_2 / 3)]
  D <- rbindlist(lapply(c('recoup_half', 'recoup_third', 'remaining_shift'), function(y) estimate_event(cohort, y, 'D')))

  results <- rbind(A, B, C, D)
  if (yr == MAIN_YEAR) {
    # ---- E. windows that do not overlap --------------------------------------------------------------------------------
    ordered <- cohort[order(driver_id, dropoff_utc_s)]
    driver <- as.integer(factor(ordered$driver_id)); time <- ordered$dropoff_utc_s
    kept <- logical(nrow(ordered)); last_driver <- 0L; last_time <- -Inf
    for (i in seq_len(nrow(ordered))) if (driver[i] != last_driver || time[i] > last_time + 12 * HOUR) {   # more than twelve hours after the last one kept
      kept[i] <- TRUE; last_driver <- driver[i]; last_time <- time[i]
    }
    E <- estimate_event(ordered[kept], 'receipts_2', 'E')
    results <- rbind(results, E)
    say('drop-offs kept so that no two windows of a driver overlap:', sum(kept))

    # ---- hour by hour ------------------------------------------------------------------------------------------------------
    pooled <- function(y, label, h) estimate_event(cohort, y, label)[scope == 'Both' & term == 'delay10'][, hour := h]
    by_hour <- rbindlist(lapply(1:12, function(h) {
      cohort[, hourly_receipts := get(paste0('receipts_', h)) - if (h > 1) get(paste0('receipts_', h - 1)) else 0]
      rbind(pooled('hourly_receipts', 'hourly', h), pooled(paste0('receipts_', h), 'cumulative', h))
    }))
    stopifnot(max(abs(by_hour[panel == 'hourly', cumsum(estimate)] - by_hour[panel == 'cumulative', estimate])) < 1e-6,   # the hours add up
              uniqueN(by_hour$n) == 1L)
    save_results(by_hour, 'receipts_by_hour', yr)
  }
  save_results(results, 'receipts', yr)

  say('RECEIPTS_COMPLETE', yr, '| cohort', nrow(cohort), '| with a trip in two hours', nrow(with_trip))
  show_table(A, sprintf('Table 4A (%s). Receipts by time (dollars)', yr))
  show_table(B, sprintf('Table 4B (%s). Two-hour receipts by place of pickup (dollars)', yr))
  show_table(C, sprintf('Table 4C (%s). Two-hour receipts by margin', yr))
  show_table(D, sprintf('Text (%s). Receipts in hours 2 to 12 plus a share q of the first two hours (dollars); remaining shift (minutes)', yr))
  options(width = 200)
  print(D[term == 'delay10' & scope == 'Both', .(outcome, estimate, se, p)])
  if (yr == MAIN_YEAR) {
    show_table(E, sprintf('Text (%s). Two-hour receipts, one drop-off per driver every twelve hours (dollars)', yr))
    cat('\nFigure 3. Receipts hour by hour, delay per 10 minutes, both airports (dollars)\n')
    print(dcast(by_hour[, .(hour, panel, cell = sprintf('%.4f (%.4f)', estimate, se))], hour ~ panel, value.var = 'cell'))
  }
}

if (task == 'exhibits') {
  delay <- read_results('receipts')[term == 'delay10' & panel %chin% c('A', 'B', 'C')]
  by_scope <- function(y) lapply(SCOPES, function(s) delay[outcome == y & scope == s])
  block <- function(outcomes, count_label) c(
    unlist(lapply(names(outcomes), function(y) est_rows(outcomes[[y]], by_scope(y)))),
    tex_row(count_label, vapply(SCOPES, function(s) { n <- unique(delay[outcome %chin% names(outcomes) & scope == s, n]); stopifnot(length(n) == 1L); int(n) }, character(1))))
  ALL <- 'Observations (complete-receipts sample)'
  write_table('receipts', 'Receipts by horizon, pickup location and margin, 2011', plain_columns(3),
    header = tex_row('Outcome', 'Pooled', 'JFK', 'LaGuardia'),
    body = c(panel_title(4, 'A. Receipts from all pickup locations by horizon'),
             block(c(receipts_2 = 'First two hours (USD)', receipts_late = 'Hours 2--12 (USD)', receipts_12 = 'Twelve hours (USD)'), ALL),
             panel_title(4, 'B. First two hours by pickup location'),
             block(c(receipts_2_same = 'Same airport, first two hours', receipts_2_outside = 'Outside, first two hours'), ALL),
             panel_title(4, 'C1. Probability of a pickup within two hours'),
             block(c(any_pickup_2 = 'Any pickup, 0--2 h (pp)'), ALL),
             panel_title(4, 'C2. Trips and receipts conditional on a pickup within two hours'),
             block(c(pickups_2 = 'Pickups, 0--2 h, given a pickup', receipts_per_trip = 'USD per trip, 0--2 h, given a pickup'), 'Observations (pickup within two hours)')),
    notes = paste(NOTE_COHORT,
                  'Each dollar coefficient gives the change in fare plus recorded tips per ten additional minutes of mean arrival delay.',
                  'Trips enter by pickup time measured from the initial drop-off. The twelve-hour sum includes the first two hours.',
                  'Panels A, B and C1 retain events with zero pickups. Panel B assigns receipts from every trip in the first two hours by pickup location.',
                  'Panel C1 measures the probability of any pickup in percentage points. Panel C2 requires at least one pickup in those two hours.',
                  NOTE_POOLED, NOTE_SPEC_EVENT, NOTE_CONTROLS, r2_range(delay), NOTE_INFERENCE))

  # Figure 3: the delay slope of receipts in each hour after the drop-off, and of receipts cumulated to that hour.
  # Intervals are 95 percent: estimate +/- t(df) x standard error.
  suppressPackageStartupMessages(library(ggplot2))
  by_hour <- read_results('receipts_by_hour')[order(panel, hour)]
  by_hour[, `:=`(low = estimate - qt(.975, df) * se, high = estimate + qt(.975, df) * se)]
  stopifnot(identical(by_hour[panel == 'hourly', hour], 1:12), identical(by_hour[panel == 'cumulative', hour], 1:12),
            all(by_hour$n == delay[outcome == 'receipts_2' & scope == 'Both', n]))        # the drop-offs of Table 4
  SERIES <- c(hourly = 'Hourly', cumulative = 'Cumulative')
  by_hour[, series := factor(panel, names(SERIES), SERIES)]
  offset <- position_dodge(width = .18)
  p <- ggplot(by_hour, aes(hour, estimate, colour = series, shape = series, linetype = series)) +
    geom_hline(yintercept = 0, colour = 'grey45', linewidth = .35) +
    geom_line(position = offset, linewidth = .7) +
    geom_errorbar(aes(ymin = low, ymax = high), position = offset, width = .12, linewidth = .4, linetype = 'solid', show.legend = FALSE) +
    geom_point(position = offset, size = 2) +
    series_scales(unname(SERIES)) +
    scale_x_continuous(breaks = 1:12) +
    labs(x = 'Hours after the airport drop-off', y = 'Change in receipts per drop-off (USD)') +
    theme_paper()
  save_figure(p, 'fig_table4_receipts', height = FIGURE_HEIGHT[['one panel']])
}
