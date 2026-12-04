# S4_welfare.R — Supplementary Section S4 (Welfare implications of delayed airport demand): Table S5.
#   Rscript 2_code/analysis/S4_welfare.R exhibits
#
# In : <RESULTS>/ledger_2011.csv (script 10), airport_hours_2011.csv (script 04)
# Out: 3_results/tables/welfare_scenarios.tex
#
# Nothing is estimated here.
#   A  The receipts that come back in hours 2 to 5 (script 10), set against what each group of drivers would collect
#      at its usual share of airport receipts.
#   B  What extra minutes at the taxi stand would cost a passenger, for ASSUMED minutes (0 to 3) and values of time
#      (10, 20, 30 dollars an hour). The wait at the stand is not in the data. The private cost adds the one estimated
#      item, the change in the mean recorded tip per card trip in hours 2 to 5 (script 04).
source('2_code/config.R')
source('2_code/analysis/functions.R')
invisible(task_arg(years = character()))

ledger <- read_results('ledger')[outcome == 'receipts']
TERMS  <- c('Hours 2-5 after, all pickups', 'Arrived empty; previous drop-off from hour +2 on', 'Dropped off here from hour -2 to hour +1')
LABELS <- c('All airport pickups', 'Previous trip ended elsewhere in hour $+2$ or later', 'Dropped off at this airport in hours $-2$ to $+1$')
groups <- ledger[match(TERMS, term)]
stopifnot(identical(groups$term, TERMS), uniqueN(groups$n) == 1L, all(is.finite(groups$se)), all(is.finite(groups$ordinary_share[-1])))
benchmark  <- groups$estimate[1] * c(1, groups$ordinary_share[-1])            # the total at each group's usual share
difference <- groups$estimate - benchmark
usual      <- c('100.0', fmt(100 * groups$ordinary_share[-1], 1))
allocation_rows <- unlist(lapply(seq_along(TERMS), function(i) c(
  tex_row(LABELS[i], est_cell(groups[i]), usual[i], fmt(benchmark[i]), if (i == 1) '' else fmt(difference[i])),
  tex_row('', se_cell(groups[i]), '', '', ''))))

tip <- read_results('airport_hours')[outcome == 'tip_dollars' & term == 'hours 2-5 after' & shock == 'delay10']
stopifnot(nrow(tip) == 1L, is.finite(tip$estimate), is.finite(tip$se))
VALUES_OF_TIME <- c(10, 20, 30)
scenario_rows <- vapply(0:3, function(minutes) {
  time_cost    <- minutes * VALUES_OF_TIME / 60
  private_cost <- time_cost[VALUES_OF_TIME == 20] + tip$estimate
  tex_row(minutes, sprintf('%.3f', c(time_cost, private_cost)))
}, character(1))
# One tabular for the two panels, four number columns each, as in the tables of the paper.
write_table('welfare_scenarios', 'Allocation of returning fares and passenger waiting-cost scenarios, 2011', '@{}l@{\\hspace{12pt}}r@{\\hspace{10pt}}r@{\\hspace{10pt}}r@{\\hspace{14pt}}r@{}',
  header = c(panel_title(5, 'A. Additional airport receipts in hours 2--5 (USD per airport)'),
             ' &  & Usual & At usual & \\\\', tex_row('Drivers', 'Additional', 'share (\\%)', 'share', 'Difference')),
  body = c(allocation_rows, '\\midrule',
           panel_title(5, 'B. Cost of additional waiting (USD per passenger)'),
           ' & \\multicolumn{3}{c}{Time cost at an hourly value of} & Private cost at\\\\', '\\cmidrule(lr){2-4}',
           tex_row('Additional wait (min)', sprintf('\\$%d', VALUES_OF_TIME), '\\$20 per hour'), '\\midrule',
           scenario_rows),
  notes = sprintf(paste('One observation is an airport in a clock hour. Panel A takes the two groups of drivers of main Table~\\ref*{tab:ledger} that the text discusses; they can overlap. Additional is the change in receipts (fares plus recorded tips) summed over hours $+2$ through $+5$ per ten additional minutes of mean arrival delay, with the airports weighted equally.',
                        'At usual share multiplies the total of the first row by the group\'s usual share of airport receipts, before rounding, and Difference subtracts it from the group\'s additional receipts.',
                        'Panel B assumes the same passenger completes the same card trip at the same fare. Time cost equals additional minutes times the hourly value divided by 60. Private cost adds the estimated change in mean recorded tip per card trip per ten additional minutes of mean arrival delay (\\$%.4f, SE %.4f), averaged over hours two through five. Waiting times and time values are assumed.',
                        'The receipts regressions use %s airport-hours and the card-tip regression uses %s. Both have the fixed effects and controls of main Table~\\ref*{tab:ledger}, whose note gives the $R^2$ of the receipts regression.', NOTE_INFERENCE_HOUR),
                  tip$estimate, tip$se, int(groups$n[1]), int(tip$n)))
