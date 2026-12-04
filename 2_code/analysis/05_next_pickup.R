# 05_next_pickup.R — Section 5.1 (Where the next fare comes from): Table 3.
#   Rscript 2_code/analysis/05_next_pickup.R 2011        estimate
#   Rscript 2_code/analysis/05_next_pickup.R exhibits    Table 3
#
# In : <PANELS>/event_panel_<year>.rds
# Out: <RESULTS>/next_pickup_<year>.csv
#      3_results/tables/matching.tex
#
# Every regression is equation (2) (see functions.R) on the drop-offs with complete twelve-hour receipts.
# Outcomes are coded 0 or 100, so a slope is in percentage points.
#   A  the next pickup whenever it comes, on the drop-offs whose next trip is located: at the same airport
#   B  the next pickup within 60 minutes, on every drop-off of the cohort. Each drop-off is in one of six classes:
#        same airport | other airport | Manhattan | elsewhere | no trip within the hour | next record not located
#      outside = other airport + Manhattan + elsewhere;  any located = same airport + outside.
source('2_code/config.R')
source('2_code/analysis/functions.R')
task <- task_arg()

if (task != 'exhibits') {
  yr     <- task
  cohort <- read_cohort(yr)
  # the rows of Table 3B are the rows of Table 4 (script 06)
  stopifnot(!anyDuplicated(cohort$event_id), all(complete.cases(cohort[, .(next_outside, receipts_2_outside, receipts_2)])))

  located <- cohort[next_located == TRUE]
  A <- estimate_event(located, 'next_observed_same', 'A')

  WITHIN_60 <- c('next_same', 'next_outside', 'next_any', 'next_other_airport', 'next_manhattan', 'next_elsewhere', 'next_none', 'next_unlocated')
  B <- rbindlist(lapply(WITHIN_60, function(y) estimate_event(cohort, y, 'B')))

  # Checks: the parts add up to their sums, slope by slope, because the regressions share sample and regressors.
  slope <- function(y) B[outcome == y][order(term, scope), estimate]
  stopifnot(max(abs(slope('next_same') + slope('next_outside') - slope('next_any'))) < 1e-8,
            max(abs(slope('next_manhattan') + slope('next_other_airport') + slope('next_elsewhere') - slope('next_outside'))) < 1e-8,
            max(abs(slope('next_any') + slope('next_none') + slope('next_unlocated'))) < 1e-8)

  save_results(rbind(A, B), 'next_pickup', yr)
  say('NEXT_PICKUP_COMPLETE', yr, '| cohort', nrow(cohort), '| next trip located', nrow(located))
  show_table(A, sprintf('Table 3A (%s). Next pickup at the same airport, no time limit (percentage points)', yr))
  show_table(B, sprintf('Table 3B (%s). Next pickup within 60 minutes (percentage points)', yr))
}

if (task == 'exhibits') {
  delay <- read_results('next_pickup')[term == 'delay10']
  by_scope <- function(y) lapply(SCOPES, function(s) delay[outcome == y & scope == s])
  observations <- function(y) tex_row('Observations (drop-offs)', vapply(SCOPES, function(s) int(delay[outcome == y & scope == s, n]), character(1)))
  # the three places that make up "outside" are set in from it
  LABELS <- c(next_same = 'Same airport, 60 min', next_outside = 'Outside, 60 min', next_other_airport = '\\quad Other airport', next_manhattan = '\\quad Manhattan',
              next_elsewhere = '\\quad Other locations', next_none = 'No next trip within hour', next_unlocated = 'Next record unlocated')
  write_table('matching', 'Location of the next pickup, 2011', plain_columns(3),
    header = tex_row('Outcome', 'Pooled', 'JFK', 'LaGuardia'),
    body = c(panel_title(4, 'A. Eventual location, conditional on a located next trip'),
             est_rows('Same airport, eventual', by_scope('next_observed_same')), observations('next_observed_same'),
             panel_title(4, 'B. Next pickup within sixty minutes, complete-receipts sample'),
             unlist(lapply(names(LABELS), function(y) est_rows(LABELS[[y]], by_scope(y)))), observations('next_same')),
    notes = paste(NOTE_COHORT,
                  'Coefficients are percentage-point changes per ten additional minutes of mean flight arrival delay at the drop-off airport and hour.',
                  'Panel A requires a usable, located next trip in the same calendar year and places no time limit on that trip.',
                  'Panel B starts the sixty-minute clock at drop-off and retains events with no trip or an unlocated next record.',
                  'Outside combines the three indented rows below it: the other airport, Manhattan and all other located pickups away from the drop-off airport.',
                  NOTE_POOLED, NOTE_SPEC_EVENT, NOTE_CONTROLS, r2_range(delay), NOTE_INFERENCE))
}
