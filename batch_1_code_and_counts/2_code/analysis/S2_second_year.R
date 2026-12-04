# S2_second_year.R — Supplementary Section S2 (2011 next to 2012): Tables S2 and S3, the tests of equal slopes across
#                    the two years, and the six outcomes of the pre-analysis note against their criteria.
#   Rscript 2_code/analysis/S2_second_year.R 2011        estimate: the regressions of Table 3 on ALL eligible drop-offs
#   Rscript 2_code/analysis/S2_second_year.R exhibits    Tables S2 and S3, two_years.csv, prespecified_2012.csv
#
# In : <PANELS>/event_panel_<year>.rds;  the results of scripts 04 to 11 for both years
# Out: <RESULTS>/next_pickup_all_eligible_<year>.csv   the regressions of Table 3 (script 05) on all eligible drop-offs,
#                                                      before the requirement of complete twelve-hour receipts
#      <RESULTS>/two_years.csv                         each year's estimate and the test that the two are equal
#      <RESULTS>/prespecified_2012.csv                 the six outcomes against their criteria
#      3_results/tables/crossyear_compact.tex      Table S2: the two years side by side
#      3_results/tables/bins_2012.tex              Table S3: Table 6 of the paper (script 08) for 2012
#
# 2012 is estimated by the scripts of the main text, run with 2012 as their year: same rules, same specifications.
# The years are estimated separately on different days, so the two estimates are treated as independent:
#   z = (b_2011 - b_2012) / sqrt(se_2011^2 + se_2012^2),   two-sided p-value from the normal distribution.
#
# The pre-analysis note (PREANALYSIS_2026_11_09.md, section 3) named six outcomes and a criterion for each in 2012:
#   C1 to C4  next pickup within 60 minutes at the same airport (negative), outside (positive), any located
#             (negative), and two-hour receipts (negative): the sign of 2011 and a p-value below 0.05 after the
#             Holm adjustment across the four
#   C5        receipts in hours 2 to 12: the 95 percent interval lies inside -0.15 to +0.15 dollars
#   C6        remaining shift: the upper limit of the 95 percent interval is below +0.5 minutes
# They are scored on two samples. "common": every outcome on the drop-offs with complete twelve-hour receipts, as
# in the paper. "outcome-specific": the three next-pickup outcomes on all eligible drop-offs, as they were scored
# before the common sample was adopted; receipts and the shift need complete receipts in either case.
source('2_code/config.R')
source('2_code/analysis/functions.R')
task <- task_arg()

if (task != 'exhibits') {
  yr     <- task
  events <- read_event_panel(yr)                                    # all eligible drop-offs
  A <- estimate_event(events[next_located == TRUE], 'next_observed_same', 'A')
  WITHIN_60 <- c('next_same', 'next_outside', 'next_any', 'next_other_airport', 'next_manhattan', 'next_elsewhere', 'next_none', 'next_unlocated')
  B <- rbindlist(lapply(WITHIN_60, function(y) estimate_event(events, y, 'B')))
  save_results(rbind(A, B), 'next_pickup_all_eligible', yr)
  say('ALL_ELIGIBLE_COMPLETE', yr, '| eligible drop-offs', nrow(events))
  show_table(A, sprintf('All eligible drop-offs (%s). Next pickup at the same airport, no time limit (percentage points)', yr))
  show_table(B, sprintf('All eligible drop-offs (%s). Next pickup within 60 minutes (percentage points)', yr))
}

if (task == 'exhibits') {
  both_years <- function(name) rbindlist(lapply(YEARS, function(yr) read_results(name, yr)), fill = TRUE)
  pair <- function(rows) { rows <- rows[order(year)]; stopifnot(identical(as.character(rows$year), YEARS), all(is.finite(rows$estimate)), all(is.finite(rows$se))); rows }
  second <- setdiff(YEARS, MAIN_YEAR)                                                            # the year set beside the year of the paper
  # The days left out of the second year, as the notes of the tables name them: "October 27 to November 11".
  sandy_days <- paste(sprintf('%s %d', month.name[as.integer(format(SANDY, '%m'))], as.integer(format(SANDY, '%d'))), collapse = ' to ')
  stopifnot(length(second) == 1L, identical(format(SANDY, '%Y'), rep(second, 2)))

  # ---- Table S2 ----------------------------------------------------------------------------------------------------------
  airport  <- both_years('airport_hours')[shock == 'delay10' & outcome == 'pickups']
  matching <- both_years('next_pickup')[scope == 'Both' & term == 'delay10']
  receipts <- both_years('receipts')[scope == 'Both' & term == 'delay10']
  paths    <- both_years('path_receipts')[term == 'difference']
  weather  <- both_years('commuting_paths')[term == 'peak_bad gap']
  ledger   <- both_years('ledger')[outcome == 'receipts']
  stopifnot(identical(pair(receipts[outcome == 'receipts_2' & panel == 'A'])$n, pair(matching[outcome == 'next_outside'])$n))    # one cohort for matching and receipts
  # One line of the table for the two years: the estimate with its stars and the standard error below it, as in
  # the tables of the paper; the rows carry the names those tables use (Table 3 calls the first row of Panel B the
  # eventual location; here it is named by what sets it apart from the next row, the absence of a time limit).
  effect <- function(label, rows) { rows <- pair(rows); est_rows(label, list(rows[1], rows[2])) }
  counts <- function(label, rows) tex_row(label, int(pair(rows)$n))
  shares <- function(label, term_name) { x <- pair(ledger[term == term_name])
    c(tex_row(label, sprintf('%.1f', 100 * x$share)), tex_row('', sprintf('[%.1f, %.1f]', 100 * x$share_low, 100 * x$share_high)),
      tex_row('\\quad Usual share', fmt(100 * x$ordinary_share, 1))) }
  # The rows of Panels B and C. The first one (Table 3, Panel A) is conditional on a located next trip, so it has fewer
  # drop-offs than the other rows of Panel B: its label says "located", and the note of the table gives its counts.
  rows <- list(no_limit = matching[outcome == 'next_observed_same'], same = matching[outcome == 'next_same'], outside = matching[outcome == 'next_outside'],
               receipts_2 = receipts[outcome == 'receipts_2' & panel == 'A'], receipts_2_outside = receipts[outcome == 'receipts_2_outside'],
               receipts_12 = receipts[outcome == 'receipts_12'],
               gap_2 = paths[outcome == 'receipts_2'], gap_12 = paths[outcome == 'receipts_12'],
               gap_2_peak_bad = weather[outcome == 'receipts_2'], gap_12_peak_bad = weather[outcome == 'receipts_12'])
  n_no_limit  <- int(pair(rows$no_limit)$n)
  r2_hours    <- fmt(pair(airport[term == 'scheduled hour'])$r2, 3)                              # Panel A, each year
  r2_dropoffs <- fmt(range(vapply(rows, function(x) range(pair(x)$r2), numeric(2))), 3)          # Panels B and C, both years
  stopifnot(identical(pair(ledger[term == 'Hours 2-5 after, all pickups'])$n, pair(airport[term == 'scheduled hour'])$n))        # Panel D: the airport-hours of Panel A
  write_table('crossyear_compact', 'Airport recovery, driver receipts and fare allocation across years', plain_columns(2),
    header = tex_row('Outcome', YEARS),
    body = c(panel_title(3, 'A. Taxi pickups at the airport'),
             effect('Scheduled hour', airport[term == 'scheduled hour']),
             effect('Hours 2--5 after, sum', airport[term == 'hours 2-5 after']),
             counts('Observations (airport-hours)', airport[term == 'scheduled hour']),
             panel_title(3, 'B. Drop-offs with complete twelve-hour receipts'),
             effect('Located next pickup at the same airport, no time limit (pp)', rows$no_limit),
             effect('Next pickup at the same airport, 60 min (pp)', rows$same),
             effect('Next pickup outside, 60 min (pp)', rows$outside),
             effect('Receipts, first two hours (USD)', rows$receipts_2),
             effect('Receipts from outside pickups, first two hours (USD)', rows$receipts_2_outside),
             effect('Receipts, twelve hours (USD)', rows$receipts_12),
             counts('Observations (drop-offs)', rows$receipts_2),
             panel_title(3, 'C. Receipts by location of the next pickup: same airport less city (USD)'),
             effect('First two hours', rows$gap_2),
             effect('Twelve hours', rows$gap_12),
             effect('First two hours, peak and adverse weather', rows$gap_2_peak_bad),
             effect('Twelve hours, peak and adverse weather', rows$gap_12_peak_bad),
             counts('Observations (drop-offs)', rows$gap_2_peak_bad),
             panel_title(3, 'D. Share of additional airport receipts, hours 2--5 (\\%)'),
             shares('Previous trip ended elsewhere in hour $+2$ or later', 'Arrived empty; previous drop-off from hour +2 on'),
             shares('Dropped off at this airport in hours $-2$ to $+1$', 'Dropped off here from hour -2 to hour +1')),
    notes = paste('One observation is an airport in a clock hour in Panels A and D and a drop-off with complete twelve-hour receipts in Panels B and C.',
                  sprintf('Each entry comes from the regression of the corresponding table of the paper, with its fixed effects and controls, estimated on each year separately; %s leaves out %s.', second, sandy_days),
                  'Panel A follows main Table~\\ref*{tab:airport}. Panel B gives the pooled coefficients of main Tables~\\ref*{tab:matching} and~\\ref*{tab:receipts};',
                  sprintf('the row without a time limit, from Panel A of main Table~\\ref*{tab:matching}, is conditional on a located next trip (%s and %s drop-offs, fewer than the other rows).', n_no_limit[1], n_no_limit[2]),
                  'Panel C gives the difference between the two next-pickup paths of main Table~\\ref*{tab:pathincome} and, for peak hours with adverse weather as defined within each year, main Table~\\ref*{tab:weather_main}.',
                  'Panel D gives two groups of drivers of main Table~\\ref*{tab:ledger} on the airport-hours of Panel A: their share of the additional airport receipts, its 95 percent delta-method interval in brackets, and their usual share. The groups can overlap; hours are counted from the scheduled arrival hour.',
                  'The other coefficients are per ten additional minutes of mean arrival delay. Observations of Panels B and C are after fixed-effect singleton removal.',
                  sprintf('$R^2$, which includes the fixed effects, is %s and %s in Panel A and lies between %s and %s in Panels B and C.', r2_hours[1], r2_hours[2], r2_dropoffs[1], r2_dropoffs[2]),
                  'Parentheses give standard errors clustered by date in Panel A and by driver and date in Panels B and C.', NOTE_STARS))

  # ---- Table S3: Table 6 of the paper for the second year ---------------------------------------------------------------------
  # write_bins_table (functions.R) is the table that script 08 writes for the main year. All four outcomes are shown,
  # whether or not the estimate of the main year is found again.
  # The share of the drop-offs with complete receipts that each group of delay holds, in each year, for the note.
  group_shares <- function(yr) { x <- read_results('delay_bin_shares', yr); stopifnot(abs(sum(x$share) - 1) < 1e-9)
    paste(paste(sprintf('%.1f', 100 * x[match(DELAY_BINS[1:3], bin), share]), collapse = ', '), 'and', sprintf('%.1f', 100 * x[bin == DELAY_BINS[4], share])) }
  write_bins_table(paste0('bins_', second), second,
    notes = paste(sprintf('The table repeats main Table~\\ref*{tab:bins} for %s, with the same outcomes, fixed effects and controls.', second),
                  sprintf('Each observation is a %s yellow-taxi drop-off at JFK or LaGuardia with complete receipts for the following twelve hours; %s are left out.', second, sandy_days),
                  'Each row compares the indicated airport-hour mean arrival delay with the reference group below five minutes. Finite upper endpoints are excluded.',
                  sprintf('The four groups hold %s percent of the drop-offs with complete receipts (%s percent in %s).', group_shares(second), group_shares(MAIN_YEAR), MAIN_YEAR),
                  'Time to pickup takes the value 720 minutes when no next trip starts within twelve hours and is missing when the next record is unlocated.',
                  'Entries are pooled coefficients, which average the two airport coefficients using the airports\' shares of estimation events.',
                  NOTE_R2, NOTE_INFERENCE))

  # ---- each year's estimate, and the test that the two are equal -------------------------------------------------------------
  drivers <- rbind(both_years('next_pickup'), both_years('receipts')[panel != 'E'])[term == 'delay10']
  wide <- dcast(drivers, panel + outcome + scope ~ year, value.var = c('estimate', 'se', 'n'))
  wide[, `:=`(difference = estimate_2011 - estimate_2012, p_equal = 2 * pnorm(-abs((estimate_2011 - estimate_2012) / sqrt(se_2011^2 + se_2012^2))))]
  fwrite(wide, file.path(RESULTS, 'two_years.csv'))

  # ---- the six outcomes of the pre-analysis note against their criteria (2012) -----------------------------------------------
  PRESPECIFIED <- c('next_same', 'next_outside', 'next_any', 'receipts_2', 'receipts_late', 'remaining_shift')
  SIGN <- c(next_same = -1, next_outside = 1, next_any = -1, receipts_2 = -1)
  score <- function(sample_label, matching_file) {
    pooled <- function(yr) rbind(read_results(matching_file, yr), read_results('receipts', yr))[
      term == 'delay10' & scope == 'Both' & outcome %chin% PRESPECIFIED & panel %chin% c('A', 'B', 'D'), .(outcome, estimate, se, p, df)]
    card <- merge(pooled('2011'), pooled('2012'), by = 'outcome', suffixes = c('_2011', '_2012'))[match(PRESPECIFIED, outcome)]
    stopifnot(nrow(card) == 6, !anyNA(card$estimate_2012))
    card[, `:=`(sample = sample_label, criterion = paste0('C', 1:6), low_2012 = estimate_2012 - qt(.975, df_2012) * se_2012,
                high_2012 = estimate_2012 + qt(.975, df_2012) * se_2012, p_holm = NA_real_)]
    card[1:4, p_holm := p.adjust(p_2012, method = 'holm')]
    card[, met := fcase(outcome %chin% names(SIGN), sign(estimate_2012) == SIGN[outcome] & p_holm < .05,
                        outcome == 'receipts_late',  low_2012 > -.15 & high_2012 < .15,
                        outcome == 'remaining_shift', high_2012 < .5)]
    card[, .(sample, criterion, outcome, estimate_2011, se_2011, estimate_2012, se_2012, p_2012, p_holm, low_2012, high_2012, met)]
  }
  card <- rbind(score('common', 'next_pickup'), score('outcome-specific', 'next_pickup_all_eligible'))
  fwrite(card, file.path(RESULTS, 'prespecified_2012.csv'))

  options(width = 220)
  cat('\nDelay per 10 minutes, both airports: each year and the test of equality\n')
  print(wide[scope == 'Both', .(panel, outcome, y2011 = sprintf('%.3f (%.3f)', estimate_2011, se_2011), y2012 = sprintf('%.3f (%.3f)', estimate_2012, se_2012),
                                difference = round(difference, 3), p_equal = round(p_equal, 3))])
  cat('\nRecovery tests and the remaining shift, both airports\n')
  print(both_years('receipts')[panel == 'D' & term == 'delay10' & scope == 'Both', .(year, outcome, estimate = round(estimate, 4), se = round(se, 4), p = round(p, 3))])
  cat('\nCancelled or diverted share, per 10 pp: airport pickups\n')
  print(both_years('airport_hours')[shock == 'cancel10' & outcome == 'pickups' & term %chin% c('scheduled hour', 'hours 2-5 after'), .(year, term, estimate = round(estimate, 2), se = round(se, 2))])
  cat('\nThe six prespecified outcomes against their criteria (2012)\n')
  print(card[, .(sample, criterion, outcome, estimate_2012 = round(estimate_2012, 3), se_2012 = round(se_2012, 3), low = round(low_2012, 3), high = round(high_2012, 3),
                 p_2012 = round(p_2012, 3), p_holm = round(p_holm, 3), met)])
}
