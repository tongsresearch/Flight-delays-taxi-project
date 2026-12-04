# 03_identification.R — Section 3.3 (What the comparison identifies): the three checks quoted in the text.
#   Rscript 2_code/analysis/03_identification.R 2011
#
# In : <PANELS>/event_panel_<year>.rds
# Out: <RESULTS>/identification_<year>.csv
#
# Every regression is equation (2) (see functions.R) with one thing changed.
#   A  without the calendar-hour effect: the same-airport next pickup within 60 minutes and two-hour receipts
#   B  outcomes fixed before the drop-off: minutes, miles and speed of the trip into the airport, without the two
#      inbound-trip controls. A delay slope here would mean that delay picks up road or demand conditions of the hour.
#   C  entry into the cohort (0 or 100), on all eligible drop-offs. Receipts are missing when a trip that starts in
#      the window cannot be counted, so whether a drop-off has complete twelve-hour receipts depends on records made
#      after it.
# The fourth check of Section 3.3, distant-origin weather, is S3_far_weather.R.
source('2_code/config.R')
source('2_code/analysis/functions.R')
yr     <- task_arg(years = MAIN_YEAR, exhibits = FALSE)
events <- read_event_panel(yr)                                      # all eligible drop-offs
cohort <- events[earnings == TRUE]

A <- rbindlist(lapply(c('next_same', 'receipts_2'), function(y)
  estimate_event(cohort, y, 'A no calendar-hour effect', fixed_effects = sub(' + hour_key', '', FIXED_EFFECTS, fixed = TRUE))))

cohort[, inbound_mph := fifelse(inbound_minutes > 0, inbound_miles / (inbound_minutes / 60), NA_real_)]
B <- rbindlist(lapply(c('inbound_minutes', 'inbound_miles', 'inbound_mph'), function(y)
  estimate_event(cohort, y, 'B inbound trip', controls = setdiff(CONTROLS, c('inbound_minutes', 'inbound_miles')))))

events[, complete_receipts := 100 * as.numeric(earnings)]
C <- estimate_event(events, 'complete_receipts', 'C entry into the cohort')

results <- rbind(A, B, C)
save_results(results, 'identification', yr)
say('IDENTIFICATION_COMPLETE', yr)
options(width = 200)
print(results[term == 'delay10' & scope == 'Both', .(panel, outcome, estimate = signif(estimate, 4), se = signif(se, 3), p = round(p, 3), n, mean_y = round(mean_y, 3))])
