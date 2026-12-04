# 02_sample.R — Section 3.1 (Linked trip records, airport-hours and driver drop-offs): Table 1.
#   Rscript 2_code/analysis/02_sample.R 2011        counts and means for one year; no regression
#   Rscript 2_code/analysis/02_sample.R exhibits    Table 1 (run after scripts 05 and 06: Panel B reads their counts)
#
# In : <PANELS>/event_panel_<year>.rds, airport_hours_<year>.rds
# Out: <RESULTS>/sample_<year>.csv    drop-offs, drivers and clock hours, by airport: all eligible drop-offs, those
#                                     with complete twelve-hour receipts, and those of them with a located next trip
#      <RESULTS>/summary_<year>.csv   n, mean, standard deviation and percentiles of the variables of the paper, for
#                                     the complete-receipts drop-offs and for the airport-hours
#      3_results/tables/sample.tex   Table 1
# Supplementary Table S1 (S1_descriptives.R) is written from summary_2011.csv and summary_2012.csv.
source('2_code/config.R')
source('2_code/analysis/functions.R')
task <- task_arg()

if (task != 'exhibits') {
  yr     <- task
  events <- read_event_panel(yr)
  hours  <- read_panel('airport_hours', yr)
  events[, `:=`(delay_minutes = 10 * delay10, cancelled_percent = 10 * cancel10)]
  hours[,  `:=`(delay_minutes = 10 * delay10, cancelled_percent = 10 * cancel10)]
  cohort <- events[earnings == TRUE]                                # receipts complete for twelve hours

  # ---- the samples ----------------------------------------------------------------------------------------------------
  count <- function(d, label) rbind(d[, .(cohort = label, events = .N, drivers = uniqueN(driver_id), clock_hours = uniqueN(hour_key)), by = airport],
                                    d[, .(airport = 'Both', cohort = label, events = .N, drivers = uniqueN(driver_id), clock_hours = uniqueN(hour_key))])
  sample <- rbind(count(events, 'eligible'), count(cohort, 'complete receipts'),
                  count(cohort[next_located == TRUE], 'complete receipts, next trip located'))
  stopifnot(uniqueN(hours$hour_key) == sample[cohort == 'eligible' & airport == 'Both', clock_hours],   # the airport-hours are the hours of the drop-offs
            nrow(hours) == 2 * uniqueN(hours$hour_key))

  # ---- the variables: a statistic is computed on the rows where the variable is not missing, and n says how many ----
  describe <- function(d, variables, level) rbindlist(lapply(SCOPES, function(a) rbindlist(lapply(variables, function(v) {
    x <- as.numeric(if (a == 'Both') d[[v]] else d[airport == a][[v]]); x <- x[!is.na(x)]
    data.table(level = level, variable = v, airport = a, n = length(x), mean = mean(x), sd = sd(x),
               p10 = quantile(x, .10), median = median(x), p90 = quantile(x, .90))
  }))))
  DROPOFF <- c('delay_minutes', 'cancelled_percent', 'scheduled_n', 'inbound_minutes', 'inbound_miles', 'wind', 'vis', 'temp',
               'next_same', 'next_outside', 'next_any', 'next_none', 'next_unlocated', 'next_observed_same', 'wait_minutes',
               'receipts_2', 'receipts_late', 'receipts_12', 'receipts_2_same', 'receipts_2_outside', 'any_pickup_2', 'pickups_2')
  HOURLY  <- c('delay_minutes', 'cancelled_percent', 'scheduled_n', 'landings', 'pickups', 'receipts', 'tip_dollars')
  summary_table <- rbind(describe(cohort, DROPOFF, 'drop-off, complete receipts'), describe(hours, HOURLY, 'airport-hour'))

  save_results(sample, 'sample', yr)
  save_results(summary_table, 'summary', yr)
  say('SAMPLE_COMPLETE', yr)
  options(width = 220)
  print(sample)
  print(summary_table[airport == 'Both', lapply(.SD, function(x) if (is.numeric(x) && !is.integer(x)) round(x, 2) else x)], nrows = 100)
}

if (task == 'exhibits') {
  sample  <- read_results('sample')
  summary_table <- read_results('summary')[level == 'drop-off, complete receipts']
  by_scope <- function(f) vapply(SCOPES, f, character(1))
  counted  <- function(label, cohort_name) tex_row(label, by_scope(function(s) int(sample[cohort == cohort_name & airport == s, events])))
  # Panel B: the drop-offs each regression used, once fixest has left out the cells with a single event
  used     <- function(label, file, table_panel, y) { r <- read_results(file)[panel == table_panel & outcome == y & term == 'delay10']
                                                      tex_row(label, by_scope(function(s) int(r[scope == s, n]))) }
  averaged <- function(label, v) tex_row(label, by_scope(function(s) fmt(summary_table[variable == v & airport == s, mean], 2)))
  write_table('sample', 'Airport drop-offs and event-weighted means, 2011', plain_columns(3),
    header = tex_row('Sample or mean', 'Pooled', 'JFK', 'LaGuardia'),
    body = c(panel_title(4, 'A. Eligible drop-offs'),
             counted('All eligible drop-offs', 'eligible'),
             counted('Complete twelve-hour receipts', 'complete receipts'),
             counted('Of those with complete receipts, next pickup located', 'complete receipts, next trip located'),
             panel_title(4, 'B. Estimation samples'),
             used('Sixty-minute pickup regressions', 'next_pickup', 'B', 'next_any'),
             used('Eventual next-pickup location regression', 'next_pickup', 'A', 'next_observed_same'),
             used('Receipts regressions', 'receipts', 'A', 'receipts_2'),
             panel_title(4, 'C. Event-weighted means'),
             averaged('Mean flight delay (minutes)', 'delay_minutes'),
             averaged('Scheduled flights cancelled or diverted (percent)', 'cancelled_percent'),
             averaged('Scheduled arrivals', 'scheduled_n'),
             averaged('Driver receipts in the first two hours (USD)', 'receipts_2'),
             averaged('Driver receipts over twelve hours (USD)', 'receipts_12')),
    notes = paste('One observation is a passenger drop-off by a yellow taxi at JFK or LaGuardia.',
                  'Panel B reports the observations used in estimation after fixed-effect singleton removal.',
                  sprintf('Panel C gives equal weight to each of the %s drop-offs with complete twelve-hour receipts before singleton removal.',
                          int(sample[cohort == 'complete receipts' & airport == 'Both', events])),
                  'Flight measures refer to the airport and scheduled arrival hour corresponding to the drop-off.',
                  'Driver receipts include fares and recorded tips from trips starting at any location within the indicated window.'))
}
