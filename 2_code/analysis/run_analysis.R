# run_analysis.R — the whole analysis, in the order of the paper.
#   Rscript 2_code/analysis/run_analysis.R             estimate everything, then write every table and figure
#   Rscript 2_code/analysis/run_analysis.R exhibits    only write the tables and figures, from the results files
#   Rscript 2_code/analysis/run_analysis.R diagnostics rerun the 2011 timing, receipts and weather checks
#
# Each script estimates one year at a time and writes its estimates to 3_results/estimates/; what it prints goes to
# 3_results/logs/analysis/<script>_<year>.log. The tables and figures are written afterwards, from the results files
# alone, so an exhibit can read the results of several scripts (Table 1 reads the counts of scripts 05 and 06,
# Table 7 the regression of script 04). The run stops at the first script that fails.
source('2_code/config.R')
step <- function(script, years, exhibits) list(script = script, years = years, exhibits = exhibits)
STEPS <- list(                                             #                 what the script produces
  step('01_setting',        '2011',      TRUE),            # Section 2       Figure 1; flight statistics in the text
  step('02_sample',         YEARS,       TRUE),            # Section 3.1     Table 1
  step('03_identification', '2011',      FALSE),           # Section 3.3     checks quoted in the text
  step('04_airport_hours',  YEARS,       TRUE),            # Section 4       Table 2, Figure 2
  step('05_next_pickup',    YEARS,       TRUE),            # Section 5.1     Table 3
  step('06_receipts',       YEARS,       TRUE),            # Section 5.2     Table 4, Figure 3
  step('07_pickup_paths',   YEARS,       TRUE),            # Section 5.3     Table 5
  step('08_long_delays',    YEARS,       TRUE),            # Section 5.4     Table 6, Figure 4
  step('09_disruptions',    '2011',      TRUE),            # Section 6.1     Table 7
  step('10_allocation',     YEARS,       TRUE),            # Section 6.2     Table 8
  step('11_weather_peak',   YEARS,       TRUE),            # Section 7       Table 9
  step('12_measurement',    '2011',      FALSE),           # Section 8       checks quoted in the text
  step('S1_descriptives',   character(), TRUE),            # Supplement S1   Table S1
  step('S2_second_year',    YEARS,       TRUE),            # Supplement S2   Tables S2 and S3
  step('S3_far_weather',    '2011',      TRUE),            # Supplement S3   Table S4
  step('S4_welfare',        character(), TRUE),            # Supplement S4   Table S5
  step('GA_graphical_abstract', character(), TRUE))        # with the submission: the graphical abstract
diagnostics <- c('gate_timing', 'hours_2_to_12', 'weather_peak_contrasts', 'weather_peak_later')
args <- commandArgs(TRUE)
if (length(args) > 1L || (length(args) == 1L && !args %in% c('exhibits', 'diagnostics')))
  stop('Usage: Rscript 2_code/analysis/run_analysis.R [exhibits|diagnostics]')
only_exhibits <- identical(args, 'exhibits')
only_diagnostics <- identical(args, 'diagnostics')
LOGS <- file.path('3_results/logs', 'analysis')
dir.create(LOGS, recursive = TRUE, showWarnings = FALSE)
run_script <- function(script, task) {
  log <- file.path(LOGS, sprintf('%s_%s.log', script, task))
  say(script, task)
  status <- system2('Rscript', c(file.path('2_code', 'analysis', paste0(script, '.R')), task), stdout = log, stderr = log)
  if (status != 0) stop(script, ' ', task, ' failed; see ', log)
}
if (!only_exhibits && !only_diagnostics) for (s in STEPS) for (yr in s$years) {
  # 12_measurement.R is the one script that reads the trip table, which is not distributed with every copy of these files
  if (s$script == '12_measurement' && !dir.exists(year_dir(yr, 'trip_table'))) {
    say('12_measurement', yr, 'LEFT OUT:', year_dir(yr, 'trip_table'), 'is not there (the build writes it). Everything else is estimated.')
    next
  }
  run_script(s$script, yr)
}
if (!only_exhibits) for (script in diagnostics) run_script(script, '2011')
if (!only_diagnostics) for (s in STEPS) if (s$exhibits) run_script(s$script, 'exhibits')
say('ANALYSIS_COMPLETE')
