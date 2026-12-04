# 11_weather_peak.R — Section 7 (Driver receipts by weather, commuting period and next pickup): Table 9.
#   Rscript 2_code/analysis/11_weather_peak.R 2011        estimate
#   Rscript 2_code/analysis/11_weather_peak.R exhibits    Table 9
#
# In : <PANELS>/event_panel_<year>.rds, next_pickup_regions_<year>.rds
# Out: <RESULTS>/commuting_peak_<year>.csv            panel A: all drop-offs of the cohort
#      <RESULTS>/commuting_peak_support_<year>.csv    drop-offs and hours in each group, by airport
#      <RESULTS>/commuting_paths_<year>.csv           panel B: by the location of the next pickup
#      3_results/tables/weather_main.tex
#
# The drop-offs with complete twelve-hour receipts in four groups (with_weather_groups in functions.R): ordinary or
# adverse local weather, crossed with off-peak and commuting-peak hours. Delay and the cancelled share get one
# slope per group. Outcomes: citywide receipts over two and over twelve hours.
#   A  equation (2) on every drop-off of the cohort: the delay slope of each group, and differences between them
#   B  equation (2) for the two next-pickup paths together (script 07): the delay slope of each path in each
#      group, the gap between the paths (same airport less city), and differences between gaps
# Exploratory: the groups were not fixed in advance, and the path can itself respond to delay.
source('2_code/config.R')
source('2_code/analysis/functions.R')
task <- task_arg()
HORIZONS <- c('receipts_2', 'receipts_12')

if (task != 'exhibits') {
  yr     <- task
  cohort <- with_weather_groups(read_cohort(yr))
  delay_of <- function(g) paste0('delay10_', g)

  # ---- A. all drop-offs of the cohort ------------------------------------------------------------------------------
  contrast <- function(plus, minus) { w <- setNames(c(rep(1, length(plus)), rep(-1, length(minus))), delay_of(c(plus, minus))); list(JFK = w, LGA = w) }
  terms <- c(setNames(as.list(delay_of(WEATHER_GROUPS)), WEATHER_GROUPS), list(
    'peak minus off-peak, ordinary weather'   = contrast('peak_ordinary', 'off_ordinary'),
    'peak minus off-peak, adverse weather'    = contrast('peak_bad', 'off_bad'),
    'adverse minus ordinary, off-peak'        = contrast('off_bad', 'off_ordinary'),
    'adverse minus ordinary, peak'            = contrast('peak_bad', 'peak_ordinary')))
  A <- rbindlist(lapply(HORIZONS, function(y) estimate_event(cohort, y, 'A', terms = terms, regressors = WEATHER_REGRESSORS)))
  support <- cohort[, .(events = .N, hours = uniqueN(hour_key), mean_delay_min = 10 * mean(delay10)), by = .(airport, group = weather_group)][order(airport, group)]
  save_results(A, 'commuting_peak', yr)
  save_results(support, 'commuting_peak_support', yr)

  # ---- B. by the location of the next pickup -------------------------------------------------------------------------
  add_pickup_path(cohort, yr)
  d <- cohort[!is.na(path)]
  rm(cohort); gc()
  gap <- function(g) setNames(c(1, -1), paste(c('same', 'city'), delay_of(g), sep = ':'))
  gap_difference <- function(g, h) c(gap(g), -gap(h))
  reported <- list()
  for (g in WEATHER_GROUPS) {
    reported[[paste(g, 'same')]] <- setNames(1, paste0('same:', delay_of(g)))
    reported[[paste(g, 'city')]] <- setNames(1, paste0('city:', delay_of(g)))
    reported[[paste(g, 'gap')]]  <- gap(g)
  }
  reported <- c(reported, list('peak_ordinary minus off_ordinary' = gap_difference('peak_ordinary', 'off_ordinary'),
                               'peak_bad minus off_bad'           = gap_difference('peak_bad', 'off_bad'),
                               'off_bad minus off_ordinary'       = gap_difference('off_bad', 'off_ordinary'),
                               'peak_bad minus peak_ordinary'     = gap_difference('peak_bad', 'peak_ordinary')))
  B <- rbindlist(lapply(HORIZONS, function(y) estimate_paths(d, y, WEATHER_REGRESSORS, reported)))
  stopifnot(uniqueN(B$n) == 1L, all(B$n == B$same_n + B$city_n))
  save_results(B, 'commuting_paths', yr)

  say('WEATHER_PEAK_COMPLETE', yr)
  options(width = 220)
  cat('\nA. Receipts, delay per 10 minutes, by local weather and commuting period (dollars)\n')
  print(dcast(A[scope == 'Both', .(term = factor(term, unique(term)), outcome, cell = sprintf('%.3f%s (%.3f)', estimate, stars, se))], term ~ outcome, value.var = 'cell'))
  print(support)
  cat('\nB. The same by the location of the next pickup\n')
  print(dcast(B[, .(term = factor(term, unique(term)), outcome, cell = sprintf('%.3f%s (%.3f)', estimate, stars, se))], term ~ outcome, value.var = 'cell'), nrows = 50)
}

if (task == 'exhibits') {
  LABELS <- c(off_ordinary = 'Off-peak, ordinary weather', off_bad = 'Off-peak, adverse weather', peak_ordinary = 'Peak, ordinary weather', peak_bad = 'Peak, adverse weather')
  all_dropoffs <- read_results('commuting_peak')[scope == 'Both' & term %chin% names(LABELS)]
  support <- read_results('commuting_peak_support')[, .(events = sum(events)), by = group][, share := 100 * events / sum(events)]
  paths   <- read_results('commuting_paths')
  stopifnot(nrow(all_dropoffs) == 8, uniqueN(all_dropoffs$n) == 1, sum(support$events) == all_dropoffs$events_given[1])
  # One tabular of six number columns for the two panels: three for two-hour and three for twelve-hour receipts.
  # Panel B fills them (same airport, city, difference). Panel A has three entries per row (the share of drop-offs
  # and one estimate per horizon), each set under two of the six columns, so they are evenly spaced.
  a_row <- function(label, share, two, twelve) sprintf('%s & \\multicolumn{2}{r}{%s} & \\multicolumn{2}{r}{%s} & \\multicolumn{2}{r@{}}{%s}\\\\', label, share, two, twelve)
  panel_a <- unlist(lapply(names(LABELS), function(g) {
    v <- all_dropoffs[term == g][match(HORIZONS, outcome)]
    c(a_row(LABELS[[g]], sprintf('%.1f', support[group == g, share]), typeset(est_cell(v[1])), typeset(est_cell(v[2]))),
      a_row('', '', se_cell(v[1]), se_cell(v[2])))
  }))
  panel_b <- unlist(lapply(names(LABELS), function(g) {
    cells <- unlist(lapply(HORIZONS, function(y) lapply(paste(g, c('same', 'city', 'gap')), function(t) paths[outcome == y & term == t])), recursive = FALSE)
    est_rows(LABELS[[g]], cells)
  }))
  a <- all_dropoffs[term == 'peak_bad'][match(HORIZONS, outcome)]
  b <- lapply(HORIZONS, function(y) paths[outcome == y])
  write_table('weather_main', 'Cumulative receipts by weather and commuting period, 2011', '@{}l@{\\hspace{12pt}}rrr@{\\hspace{12pt}}rrr@{}',
    header = c(panel_title(7, 'A. All drop-offs with complete receipts'),
               a_row('Weather and commuting period', 'Share (\\%)', 'Two hours', 'Twelve hours')),
    body = c(panel_a,
             a_row('Observations (drop-offs)', '', int(a$n[1]), int(a$n[2])),
             a_row('$R^2$', '', fit_r2(all_dropoffs[outcome == HORIZONS[1]]), fit_r2(all_dropoffs[outcome == HORIZONS[2]])),
             '\\midrule', panel_title(7, 'B. By location of the next pickup'),
             ' & \\multicolumn{3}{c}{Two hours} & \\multicolumn{3}{c}{Twelve hours}\\\\', '\\cmidrule(lr){2-4}\\cmidrule(l){5-7}',
             tex_row('Weather and commuting period', rep(c('Same airport', 'City', 'Difference'), 2)), '\\midrule',
             panel_b,
             tex_row('Observations (drop-offs)', rep(c(int(paths$same_n[1]), int(paths$city_n[1]), ''), 2)),
             sprintf('$R^2$ & \\multicolumn{3}{c}{%s} & \\multicolumn{3}{c}{%s}\\\\', fit_r2(b[[1]]), fit_r2(b[[2]]))),
    notes = paste('One observation is a JFK or LaGuardia drop-off with complete receipts for the following twelve hours. Each coefficient gives the change in receipts from all pickup locations (USD) per ten additional minutes of mean arrival delay at that airport and hour.',
                  'Receipts include fares and recorded tips on trips starting within two or twelve hours of drop-off, including zero when no trip starts.',
                  'Peak covers weekdays 07:00--09:59 and 16:00--18:59; adverse weather means wind at or above the airport\'s 95th percentile or visibility at or below its 5th percentile. Share is the share of all drop-offs with complete receipts that fall in the group, before fixed-effect singleton removal.',
                  'Panel B retains drop-offs whose immediate next pickup within twelve hours is at the airport of the drop-off (same airport) or in the five boroughs outside both airports (city). Its observations cover the four groups together. Difference is the same-airport slope less the city slope.',
                  'In each regression every airport has four group-specific delay and cancellation slopes and an adverse-weather indicator for peak and for off-peak hours. Airport weights are estimation-sample drop-off shares, common to both paths in Panel B, where fixed effects and controls are specific to the path.',
                  NOTE_SPEC_EVENT, NOTE_R2, NOTE_INFERENCE))
}
