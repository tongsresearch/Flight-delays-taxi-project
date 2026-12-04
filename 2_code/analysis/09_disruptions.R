# 09_disruptions.R — Section 6.1 (Delay, cancellation and the return of airport pickups): Table 7, and the driver
#                    regression with the hours around quoted in the text.
#   Rscript 2_code/analysis/09_disruptions.R 2011        estimate
#   Rscript 2_code/analysis/09_disruptions.R exhibits    Table 7 (reads the results of script 04)
#
# In : <PANELS>/event_panel_<year>.rds, flight_hours_<year>.rds;  <RESULTS>/airport_hours_2011.csv (script 04)
# Out: <RESULTS>/dropoff_timing_<year>.csv
#      3_results/tables/disruptions.tex
#
# Table 7 is read off the regression of Table 2: equation (2) holds the delay and the cancelled or diverted share of
# every hour, and script 04 reports the sums of slopes for both.
# In the text: equation (1) for two-hour receipts with the delay and the cancelled share of every hour from six
# before to three after the drop-off hour entered together. A drop-off k hours AFTER a delayed hour carries that
# hour's delay as "delay10_before k", so the slope "k = 2" is for the drivers who dropped off two hours after it.
source('2_code/config.R')
source('2_code/analysis/functions.R')
task <- task_arg(years = MAIN_YEAR)

if (task != 'exhibits') {
  yr <- task
  K_DROPOFF <- -3:6
  cohort <- read_cohort(yr)[, c('event_id', 'airport', 'driver_id', 'date', 'wh', 'origin', 'hour_key', CONTROLS, 'receipts_2'), with = FALSE]
  add_hours_around(cohort, yr, K_DROPOFF)
  results <- estimate_event(cohort, 'receipts_2', 'hours around', regressors = hours_around(K_DROPOFF),
                            terms = setNames(as.list(around('delay10', K_DROPOFF)), sprintf('k = %d', K_DROPOFF)))
  save_results(results, 'dropoff_timing', yr)
  say('DROPOFF_TIMING_COMPLETE', yr)
  cat('\nTwo-hour receipts by the hour of the drop-off relative to a delayed hour, per 10 minutes of delay (dollars)\n')
  print(dcast(results[, .(term = factor(term, unique(term)), scope, cell = sprintf('%.3f%s (%.3f)', estimate, stars, se))], term ~ scope, value.var = 'cell'))
  print(results[term == 'k = 0', .(scope, n)])
}

if (task == 'exhibits') {
  hours <- read_results('airport_hours')
  OUTCOMES <- c(landings = 'Domestic arrivals', pickups = 'Taxi pickups')
  WINDOWS  <- c('scheduled hour', 'hours 2-5 after')
  SHOCKS   <- c(delay10 = 'Mean arrival delay, $+10$ minutes', cancel10 = 'Cancelled or diverted, $+10$ percentage points')
  # One regression per outcome holds both kinds of disruption. A row of the table is one kind of disruption; its
  # four entries are the slope of each outcome in the scheduled hour and summed over hours 2 to 5.
  cells <- function(x) unlist(lapply(names(OUTCOMES), function(y) lapply(WINDOWS, function(w) hours[outcome == y & shock == x & term == w])), recursive = FALSE)
  both  <- function(values) sprintf('\\multicolumn{2}{c}{%s}', values)                      # one entry under the two columns of a regression
  n <- vapply(names(OUTCOMES), function(y) { v <- unique(hours[outcome == y, n]); stopifnot(length(v) == 1L); int(v) }, character(1))
  write_table('disruptions', 'Airport activity after delays and after cancellations or diversions, 2011', '@{}l@{\\hspace{12pt}}rr@{\\hspace{12pt}}rr@{}',
    header = c(sprintf(' & %s\\\\', paste(both(OUTCOMES), collapse = ' & ')), '\\cmidrule(lr){2-3}\\cmidrule(l){4-5}',
               ' & Scheduled & Hours 2--5 & Scheduled & Hours 2--5\\\\',
               'Disruption in the scheduled hour & hour & after, sum & hour & after, sum\\\\'),
    body = c(unlist(lapply(names(SHOCKS), function(x) est_rows(SHOCKS[[x]], cells(x)))),
             '\\midrule',
             sprintf('Observations (airport-hours) & %s\\\\', paste(both(n), collapse = ' & ')),
             sprintf('$R^2$ & %s\\\\', paste(both(vapply(names(OUTCOMES), function(y) fit_r2(hours[outcome == y]), character(1))), collapse = ' & '))),
    notes = paste('One observation is an airport in a clock hour. For each outcome one regression, equation (2), contains the mean arrival delay and the share of scheduled flights cancelled or diverted in every hour from $-3$ through $+12$, so each row holds the other kind of disruption fixed.',
                  'The first row gives the change per ten additional minutes of mean arrival delay and repeats Table~\\ref{tab:airport}. The second gives the change per ten additional percentage points of flights cancelled or diverted.',
                  'Domestic arrivals count reporting carriers\' flights by the hour they reach the gate.',
                  'Hours 2--5 after sums the hourly coefficients: a positive sum after a negative scheduled-hour entry means that activity missing from the scheduled hour appears later.',
                  'Estimates weight the two airports equally.', NOTE_SPEC_HOUR, 'Controls follow Table~\\ref{tab:airport}.', NOTE_R2, NOTE_INFERENCE_HOUR))
}
