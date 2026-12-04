# S1_descriptives.R — Supplementary Section S1: Table S1, the descriptive statistics of both years.
#   Rscript 2_code/analysis/S1_descriptives.R exhibits
#
# In : <RESULTS>/summary_2011.csv, summary_2012.csv (script 02)
# Out: 3_results/tables/suppdesc.tex
# Nothing is estimated here.
source('2_code/config.R')
source('2_code/analysis/functions.R')
invisible(task_arg(years = character()))

summary_table <- rbindlist(lapply(YEARS, function(yr) read_results('summary', yr)[airport == 'Both']))
# the rows carry the names the tables of the paper use for the same variables (Tables 1 to 4)
PANELS_S1 <- list(
  list(title = 'A. Drop-offs with complete twelve-hour receipts', level = 'drop-off, complete receipts', unit = 'drop-offs',
       rows = c(delay_minutes = 'Mean delay (min)', next_same = 'Next pickup at the same airport, 60 min (\\%)', next_outside = 'Next pickup outside, 60 min (\\%)',
                receipts_2 = 'Receipts, first two hours (USD)', receipts_12 = 'Receipts, twelve hours (USD)')),
  list(title = 'B. Airport-hours', level = 'airport-hour', unit = 'airport-hours',
       rows = c(scheduled_n = 'Scheduled arrivals', landings = 'Domestic arrivals', delay_minutes = 'Mean delay (min)',
                pickups = 'Taxi pickups', receipts = 'Receipts (USD)')))
two_decimals <- function(x) formatC(x, format = 'f', digits = 2, big.mark = ',')
both <- function(values) sprintf('\\multicolumn{2}{c}{%s}', values)                     # one entry under the two columns of a year
body <- unlist(lapply(PANELS_S1, function(panel) {
  rows <- vapply(names(panel$rows), function(v) {
    x <- summary_table[level == panel$level & variable == v][order(year)]
    stopifnot(identical(as.character(x$year), YEARS))
    tex_row(panel$rows[[v]], two_decimals(c(x$mean[1], x$sd[1], x$mean[2], x$sd[2])))
  }, character(1), USE.NAMES = FALSE)
  n <- unique(summary_table[level == panel$level & variable %chin% names(panel$rows), .(year, n)])[order(year)]
  stopifnot(identical(as.character(n$year), YEARS))                                   # one count per year in a panel
  c(panel_title(5, panel$title), rows, sprintf('Observations (%s) & %s\\\\', panel$unit, paste(both(int(n$n)), collapse = ' & ')))
}))
write_table('suppdesc', 'Descriptive statistics by year and unit of observation', '@{}l@{\\hspace{12pt}}rr@{\\hspace{12pt}}rr@{}',
  header = c(sprintf(' & %s\\\\', paste(both(YEARS), collapse = ' & ')), '\\cmidrule(lr){2-3}\\cmidrule(l){4-5}', tex_row('Variable', rep(c('Mean', 'SD'), 2))),
  body = body,
  notes = paste('One observation is a drop-off in Panel A and an airport in a clock hour in Panel B, the two airports taken together. Each panel gives every observation equal weight.',
                'Both panels use the mean delay of the flights scheduled for an airport-hour: Panel A counts it once for each drop-off with complete receipts in that hour, Panel B once. A 10:42 drop-off and a 10:55 drop-off at the same airport on the same day share one value.',
                'The next-pickup rows give the percentage of drop-offs whose next pickup within sixty minutes is at the airport of the drop-off or at another located place.',
                'Scheduled arrivals and domestic arrivals count the reporting carriers\' domestic flights scheduled for the hour and those reaching the gate in it.',
                'Receipts include fares and recorded tips in nominal dollars; in Panel A they are per drop-off over the hours after it, in Panel B per airport-hour from the airport pickups with usable amounts.',
                'Panel A counts precede fixed-effect singleton removal; Panel B covers all shared sample hours before the regression with the surrounding hours.'))
