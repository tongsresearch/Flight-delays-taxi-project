# functions.R — what the analysis scripts share: the two regressions of the paper, the groups of drop-offs that
# more than one table uses, and the helpers that write a LaTeX table. Sourced after config.R, never run on its own.
#
# Every analysis script is run from the package folder in one of two ways:
#   Rscript 2_code/analysis/06_receipts.R 2011        estimate for one year; the estimates go to 3_results/estimates/
#   Rscript 2_code/analysis/06_receipts.R exhibits    write the script's tables and figures from 3_results/estimates/
# The second way reads the results files and not the panels, so the exhibits can be rebuilt without the data (the
# map of Figure 1 also reads 1_raw_data/taxi_zones.geojson).
suppressPackageStartupMessages(library(fixest))
setFixest_nthreads(4)
setFixest_notes(FALSE)

RESULTS   <- Sys.getenv('TAXI_RESULTS', '3_results/estimates')   # one CSV file per set of estimates
TABLES    <- file.path('3_results', 'tables')        # the tables, as LaTeX
FIGURES   <- '3_results/figures'                               # the figures, as PDF
MAIN_YEAR <- '2011'                                      # the year of the main text; 2012 is in the supplement
for (folder in c(RESULTS, TABLES, FIGURES)) dir.create(folder, recursive = TRUE, showWarnings = FALSE)

# The task of this run: a year (estimate) or 'exhibits' (write tables and figures).
task_arg <- function(years = YEARS, exhibits = TRUE) {
  task <- commandArgs(TRUE)[1]
  allowed <- c(years, if (exhibits) 'exhibits')
  if (is.na(task) || !task %in% allowed) stop('run this script with one of: ', paste(allowed, collapse = ', '))
  task
}

save_results <- function(rows, name, yr) fwrite(cbind(year = yr, rows), file.path(RESULTS, sprintf('%s_%s.csv', name, yr)))
read_results <- function(name, yr = MAIN_YEAR) {
  rows <- fread(file.path(RESULTS, sprintf('%s_%s.csv', name, yr)), na.strings = '')
  if ('stars' %in% names(rows)) rows[, stars := fifelse(is.na(stars), '', as.character(stars))]   # no star is an empty string
  rows[]
}
read_panel <- function(name, yr) as.data.table(readRDS(file.path(PANELS, sprintf('%s_%s.rds', name, yr))))

stars <- function(p) fcase(p < .01, '***', p < .05, '**', p < .10, '*', default = '')

# ---- equation (2), the drop-off regression ------------------------------------------------------------------------------
#   Y_e = b_a D_ah + k_a C_ah + X_e' g_a + driver x airport + date x airport + weekday-hour x airport
#         + origin x airport + calendar hour + e_e
#
#   e      a drop-off at airport a by driver i, in clock hour h
#   D_ah   delay10: mean delay of the flights scheduled to arrive at a in h, early arrivals as zero, in units of 10 minutes
#   C_ah   cancel10: share of those flights cancelled or diverted, in units of 10 percentage points
#   X_e    scheduled flights and their square; minutes and miles of the trip into the airport; wind, visibility and
#          temperature with squares; precipitation and the indicator that it was not reported
#   Every slope (b, k, g) and every fixed effect except the calendar hour is specific to the airport.
#   Standard errors are clustered by driver and by date (two-way).
# "Both" (printed as Pooled) is the average of the two airport slopes weighted by each airport's share of the events
# the model used.
EXPOSURE <- c('delay10', 'cancel10')
CONTROLS <- c('scheduled_n', 'scheduled_sq', 'inbound_minutes', 'inbound_miles',
              'wind', 'wind_sq', 'vis', 'vis_sq', 'temp', 'temp_sq', 'precip_observed', 'precip_missing')
FIXED_EFFECTS <- 'airport^driver_id + airport^date + airport^wh + airport^origin + hour_key'
SCOPES <- c('Both', AIRPORTS)

# The event panel: one row per eligible drop-off. The paper's driver regressions start from the drop-offs whose
# receipts are complete for the next twelve hours (earnings == TRUE).
read_event_panel <- function(yr) read_panel('event_panel', yr)
read_cohort      <- function(yr) read_event_panel(yr)[earnings == TRUE]

# Equation (2) for one outcome on the events where the outcome is not missing.
# Returns one row per term and scope (Both, JFK, LGA).
#   regressors   the variables of interest, each with a slope per airport (default: delay10 and cancel10)
#   terms        what to report, by name: a vector of regressors whose slopes are added up, or
#                list(JFK = weights, LGA = weights) with named weights for a weighted sum
estimate_event <- function(events, outcome, panel_label = '', regressors = EXPOSURE,
                           terms = as.list(setNames(regressors, regressors)),
                           controls = CONTROLS, fixed_effects = FIXED_EFFECTS, cluster = 'date') {
  needed  <- unique(c(outcome, 'airport', 'driver_id', 'date', 'wh', 'origin', 'hour_key', regressors, controls, cluster))
  events  <- events[!is.na(get(outcome)), ..needed]                # only the columns this regression reads
  slopes  <- paste(sprintf('airport:%s', c(regressors, controls)), collapse = ' + ')
  two_way <- as.formula(paste('~ driver_id +', cluster))
  repaired <- FALSE                                               # did fixest "repair" the covariance matrix? (see below)
  model   <- withCallingHandlers(
    feols(as.formula(sprintf('%s ~ %s | %s', outcome, slopes, fixed_effects)), events, vcov = two_way, mem.clean = length(regressors) > 10),
    warning = function(w) if (grepl('not positive definite', conditionMessage(w))) { repaired <<- TRUE; invokeRestart('muffleWarning') })
  used    <- events[obs(model), c(outcome, 'airport', 'driver_id', 'date'), with = FALSE]   # fixest leaves out cells with a single event
  share   <- used[, .N, by = airport][, setNames(N / sum(N), airport)][AIRPORTS]
  df      <- degrees_freedom(model, type = 't')                    # number of clusters of the smaller dimension, minus one
  # A two-way clustered covariance matrix need not be positive definite. fixest then replaces its non-positive eigenvalues
  # ("repair"). With the hours around (09_disruptions.R) one indicator of an hour without flights is almost never one
  # at JFK and its variance is of the order of 1e14. The eigenvalue decomposition of a matrix on that scale has rounding
  # error of about 0.02, the size of the variances of the delay terms, so the repaired standard errors of those terms
  # were inflated by up to 84 percent and changed between runs on numerically equivalent data. In that case the matrix
  # is recomputed and used as it is. Its block for the reported terms is well behaved: the variance of every reported
  # combination is positive (checked below), and it agrees to 1e-15 between two runs.
  b <- coef(model)
  V <- if (repaired) suppressWarnings(vcov(model, vcov = two_way, vcov_fix = FALSE)) else vcov(model)
  if (repaired) say('covariance matrix not positive definite for', outcome, '(', panel_label, '): used as computed, without the eigenvalue repair')

  rows <- CJ(term = names(terms), scope = SCOPES, sorted = FALSE)
  rows[, c('estimate', 'se', 'n', 'mean_y') := {
    weight <- if (scope == 'Both') share else setNames(as.numeric(AIRPORTS == scope), AIRPORTS)
    l <- numeric(0)                                                # the linear combination of coefficients
    for (a in AIRPORTS) {
      w <- terms[[term]]
      w <- if (is.list(w)) w[[a]] else setNames(rep(1, length(w)), w)
      l <- c(l, setNames(weight[[a]] * w, sprintf('airport%s:%s', a, names(w))))
    }
    y <- if (scope == 'Both') used[[outcome]] else used[airport == scope][[outcome]]
    list(sum(l * b[names(l)]), sqrt(drop(l %*% V[names(l), names(l)] %*% l)), length(y), mean(y))
  }, by = .(term, scope)]
  stopifnot(is.finite(rows$se), rows$se > 0)                       # the variance of every reported combination is positive
  rows[, `:=`(p = 2 * pt(-abs(estimate / se), df), panel = panel_label, outcome = outcome,
              events_given = nrow(events), drivers = uniqueN(used$driver_id), dates = uniqueN(used$date),
              df = df, within_r2 = r2(model, 'wr2'), r2 = unname(r2(model, 'r2')))]
  rows[, stars := stars(p)]
  setcolorder(rows, c('panel', 'outcome', 'term', 'scope', 'estimate', 'se', 'p', 'stars', 'n', 'mean_y'))
  rows[]
}

# Printed to the log: one column per outcome; for each scope the delay slope with stars, its standard error in
# parentheses, then the cancellation slope, the mean of the outcome and the number of events.
show_table <- function(results, title, digits = 3) {
  number <- function(x) formatC(x, format = 'f', digits = digits, big.mark = ',')
  outcomes <- unique(results$outcome)
  cat('\n', title, '\n', sep = '')
  cat('| |', paste(outcomes, collapse = ' | '), '|\n')
  cat('|---|', paste(rep('---', length(outcomes)), collapse = '|'), '|\n', sep = '')
  line <- function(label, values) cat('|', label, '|', paste(values, collapse = ' | '), '|\n')
  cell <- function(sc, tm, what) vapply(outcomes, function(o) {
    r <- results[outcome == o & scope == sc & term == tm]
    switch(what, estimate = paste0(number(r$estimate), r$stars), se = sprintf('(%s)', number(r$se)),
           mean = number(r$mean_y), n = formatC(r$n, format = 'd', big.mark = ','))
  }, character(1))
  for (sc in SCOPES) {
    line(sprintf('**%s** — delay, per 10 min', sc), cell(sc, 'delay10', 'estimate'))
    line('', cell(sc, 'delay10', 'se'))
    line('cancelled, per 10 pp', cell(sc, 'cancel10', 'estimate'))
    line('', cell(sc, 'cancel10', 'se'))
    line('mean of outcome', cell(sc, 'delay10', 'mean'))
    line('events', cell(sc, 'delay10', 'n'))
  }
}

# ---- flights in the hours around ----------------------------------------------------------------------------------------
# around('delay10', 2) is delay two hours BEFORE the row's hour; around('delay10', -1) is delay one hour AFTER it.
around <- function(v, k) sprintf('%s_%s%d', v, ifelse(k < 0, 'after', 'before'), abs(k))

# Adds delay10 and cancel10 of the hours around each row's hour, for every k in `hours_before` (negative: after).
# An hour in which no scheduled flight arrived has no delay, and an hour without a scheduled flight has no cancelled
# share. Their values stay unknown: the variable is entered as zero TOGETHER WITH an indicator (nodelay_*, noflight_*),
# as for unreported precipitation, so the regression never reads them as a measured zero. An hour outside the year
# is missing, and the row then drops out of the regression.
add_hours_around <- function(d, yr, hours_before) {
  flights <- read_panel('flight_hours', yr)
  for (k in hours_before) {
    names <- c(around('delay10', k), around('cancel10', k), around('nodelay', k), around('noflight', k))
    shifted <- flights[, .(airport, hour_key = hour_key + k,
                           delay = fifelse(is.na(delay10), 0, delay10), cancel = fifelse(is.na(cancel10), 0, cancel10),
                           nodelay = as.numeric(is.na(delay10)), noflight = as.numeric(is.na(cancel10)))]
    d[, (names) := NA_real_]
    d[shifted, on = .(airport, hour_key), (names) := .(i.delay, i.cancel, i.nodelay, i.noflight)]
  }
  invisible(d)
}
# The regressors for a set of hours: delay and cancelled share of each, and the indicators of the hours other than
# the row's own (in its own hour both are always known, by the sample rules).
hours_around <- function(hours_before) {
  others <- setdiff(hours_before, 0)
  c(around('delay10', hours_before), around('cancel10', hours_before), around('nodelay', others), around('noflight', others))
}

# ---- equation (1), the airport-hour regression ---------------------------------------------------------------------------
#   Y_at = sum_k b_ak D_a,t-k + sum_k k_ak C_a,t-k + X_at' g_a + date x airport + weekday-hour x airport + calendar hour + u_at
# k runs over K_SET: k = 0 is the scheduled hour itself, k > 0 the outcome k hours AFTER it, k < 0 the outcome before it.
# Standard errors clustered by date. A reported quantity is the equal-weight average over the two airports of a
# sum (or a weighted sum) of slopes; its standard error uses the full covariance matrix.
K_SET <- -3:12
CONTROLS_HOUR <- c('scheduled_n', 'scheduled_sq', 'wind', 'wind_sq', 'vis', 'vis_sq', 'temp', 'temp_sq', 'precip_observed', 'precip_missing')
FIXED_EFFECTS_HOUR <- 'airport^date + airport^wh + hour_key'

# terms: a named list of what to report. Each element is a vector of regressors, whose slopes are added up, or a
# named vector of weights on regressors, for a weighted sum (a mean over hours has weights 1 / number of hours).
# Returns one row per term.
estimate_hours <- function(hours, outcome, regressors, terms) {
  hours  <- hours[!is.na(get(outcome))]
  slopes <- paste(sprintf('airport:%s', c(regressors, CONTROLS_HOUR)), collapse = ' + ')
  model  <- feols(as.formula(sprintf('%s ~ %s | %s', outcome, slopes, FIXED_EFFECTS_HOUR)), hours, vcov = ~ date)
  b <- coef(model); V <- vcov(model); df <- degrees_freedom(model, type = 't')
  rows <- rbindlist(lapply(names(terms), function(name) {
    w <- terms[[name]]
    if (is.character(w)) w <- setNames(rep(1, length(w)), w)
    l <- unlist(lapply(AIRPORTS, function(a) setNames(w / length(AIRPORTS), sprintf('airport%s:%s', a, names(w)))))   # the two airports weigh the same
    data.table(outcome = outcome, term = name, estimate = sum(l * b[names(l)]), se = sqrt(drop(l %*% V[names(l), names(l)] %*% l)))
  }))
  mean_outcome <- mean(hours[obs(model)][[outcome]])               # before the next line: `rows` has a column named outcome
  rows[, `:=`(p = 2 * pt(-abs(estimate / se), df), n = nobs(model), mean_y = mean_outcome, df = df, within_r2 = unname(r2(model, 'wr2')), r2 = unname(r2(model, 'r2')))]
  rows[, stars := stars(p)]
  rows[]
}

# ---- groups of drop-offs that more than one table uses ----------------------------------------------------------------------
# Mean delay of the hour in bins (Table 6): indicators for 5-15, 15-30, 30-60 and 60 minutes or more; under 5 is the reference.
DELAY_CUTS <- c(5, 15, 30, 60, Inf)
DELAY_BINS <- paste0('delay_', c('5_15', '15_30', '30_60', '60_up'))
add_delay_bins <- function(events) {
  for (b in seq_along(DELAY_BINS))
    set(events, j = DELAY_BINS[b], value = as.numeric(10 * events$delay10 >= DELAY_CUTS[b] & 10 * events$delay10 < DELAY_CUTS[b + 1]))
  invisible(events)
}

# Where the driver's next pickup within twelve hours is (Tables 5 and 9): at the airport of the drop-off ("same") or
# in the five boroughs outside both airports ("city"). Every other drop-off has no path: next pickup at the other
# airport or outside the city, next record not located, or no pickup within twelve hours.
BOROUGHS <- c('Manhattan', 'Brooklyn', 'Queens', 'Bronx', 'Staten Island')
add_pickup_path <- function(events, yr) {
  regions <- read_panel('next_pickup_regions', yr)                 # build step 13: the borough of the next pickup
  stopifnot(!anyDuplicated(regions$event_id), 'borough_720' %in% names(regions))
  events[regions, on = 'event_id', borough := i.borough_720]
  events[, path := fcase(place_720 == 'same', 'same',
                         place_720 %chin% c('manhattan', 'elsewhere') & borough %chin% BOROUGHS, 'city')]
  invisible(events)
}

# Equation (2) for the two paths at once. Every slope and every fixed effect is specific to the path as well as to
# the airport (the calendar-hour effect is specific to the path), so each path has its own regression; estimating the
# two together gives the covariance between their slopes, which a difference between paths needs: drivers and dates
# are common to the two paths, and the standard errors are clustered by both.
#   d            the drop-offs that have a path (see add_pickup_path)
#   regressors   the variables of interest, each with a slope per airport and path
#   reported     what to report, by name: weights named '<path>:<regressor>', for example
#                c('same:delay10' = 1, 'city:delay10' = -1) for the same-airport slope less the city slope
# The two airports are weighted by their shares of the drop-offs the model used, the same weights for both paths.
estimate_paths <- function(d, outcome, regressors, reported) {
  d[, cell := paste(airport, path, sep = '_')]
  slopes <- paste(sprintf('cell:%s', c(regressors, CONTROLS)), collapse = ' + ')
  model  <- feols(as.formula(sprintf('%s ~ %s | cell^driver_id + cell^date + cell^wh + cell^origin + path^hour_key', outcome, slopes)),
                  d, vcov = ~ driver_id + date)
  used  <- d[obs(model)]
  share <- used[, .N, by = airport][, setNames(N / sum(N), airport)]
  b <- coef(model); V <- vcov(model); df <- degrees_freedom(model, type = 't')
  L <- t(vapply(reported, function(w) {
    l <- setNames(numeric(length(b)), names(b))
    for (name in names(w)) {
      part  <- strsplit(name, ':', fixed = TRUE)[[1]]
      cells <- sprintf('cell%s_%s:%s', names(share), part[1], part[2])
      stopifnot(all(cells %in% names(b)))
      l[cells] <- l[cells] + w[[name]] * share
    }
    l
  }, numeric(length(b))))
  estimate <- drop(L %*% b)
  se <- sqrt(diag(L %*% V %*% t(L)))
  rows <- data.table(outcome = outcome, term = names(reported), estimate = estimate, se = se, p = 2 * pt(-abs(estimate / se), df), df = df,
                     n = nrow(used), same_n = used[path == 'same', .N], city_n = used[path == 'city', .N],
                     same_mean = used[path == 'same', mean(get(outcome))], city_mean = used[path == 'city', mean(get(outcome))],
                     drivers = uniqueN(used$driver_id), dates = uniqueN(used$date), within_r2 = unname(r2(model, 'wr2')), r2 = unname(r2(model, 'r2')))
  stopifnot(is.finite(rows$se))
  rows[, stars := stars(p)]
  rows[]
}

# Local weather and commuting period of the hour of the drop-off (Table 9). Adverse weather: the airport's wind at or
# above its 95th percentile, or its visibility at or below its 5th percentile, over the hours of the cohort. Peak:
# weekdays 07:00-09:59 and 16:00-18:59, New York time. Four groups, each with its own slopes on delay and on the
# cancelled share; the level of adverse weather may differ between peak and off-peak hours (the period itself is
# absorbed by the weekday-hour effect).
WEATHER_GROUPS <- c('off_ordinary', 'off_bad', 'peak_ordinary', 'peak_bad')
WEATHER_REGRESSORS <- c(as.vector(outer(EXPOSURE, WEATHER_GROUPS, paste, sep = '_')), 'bad_off', 'bad_peak')
with_weather_groups <- function(cohort) {
  hours <- unique(cohort[, .(airport, hour_key, wind, vis)])
  hours[, bad := as.integer(wind >= quantile(wind, .95) | vis <= quantile(vis, .05)), by = airport]
  clock <- as.POSIXlt(hours$hour_key * HOUR, origin = '1970-01-01', tz = NY)
  hours[, period := fifelse(clock$wday %in% 1:5 & clock$hour %in% c(7:9, 16:18), 'peak', 'off')]
  cohort <- merge(cohort, hours[, .(airport, hour_key, bad, period)], by = c('airport', 'hour_key'))
  cohort[, weather_group := paste(period, ifelse(bad == 1, 'bad', 'ordinary'), sep = '_')]
  for (g in WEATHER_GROUPS) for (x in EXPOSURE) set(cohort, j = paste(x, g, sep = '_'), value = cohort[[x]] * (cohort$weather_group == g))
  for (p in c('off', 'peak')) set(cohort, j = paste0('bad_', p), value = cohort$bad * (cohort$period == p))
  cohort
}

# ---- LaTeX tables ----------------------------------------------------------------------------------------------------------
# A number with k decimals; a rounded zero carries no sign; a missing value is a dash.
fmt <- function(x, k = 3) ifelse(is.na(x), '---', sub('^-(0\\.?0*)$', '\\1', formatC(x, format = 'f', digits = k)))
int <- function(x) formatC(x, format = 'd', big.mark = ',')
tex_stars <- function(s) ifelse(nzchar(s), paste0('\\sym{', s, '}'), '')
# Typography of a cell: a minus sign before a number, an en dash between two numbers. Cells that already carry math stay as they are.
typeset <- function(v) {
  plain <- !grepl('$', v, fixed = TRUE)
  v[plain] <- gsub('(^|[ (\\[,])-([0-9])', '\\1$-$\\2', v[plain], perl = TRUE)
  v[plain] <- gsub('([0-9])-([0-9])', '\\1--\\2', v[plain], perl = TRUE)
  v
}
tex_row <- function(...) paste0(paste(typeset(c(...)), collapse = ' & '), '\\\\')
# One estimate as two cells, one above the other: the estimate with its stars, and the standard error in parentheses.
one_row <- function(rows) { stopifnot(nrow(rows) == 1L, is.finite(rows$estimate), is.finite(rows$se)); rows }
est_cell <- function(rows) { r <- one_row(rows); paste0(fmt(r$estimate), tex_stars(r$stars)) }
se_cell  <- function(rows) sprintf('(%s)', fmt(one_row(rows)$se))
# Two table rows for one outcome: `cells` is a list of one-row estimates, one per column.
est_rows <- function(label, cells) c(tex_row(label, vapply(cells, est_cell, character(1))), tex_row('', vapply(cells, se_cell, character(1))))
panel_title <- function(columns, title, style = 'textit', space = 3)
  c(sprintf('\\addlinespace[%dpt]', space), sprintf('\\multicolumn{%d}{@{}l}{\\%s{%s}}\\\\', columns, style, title))
# R-squared of the one regression a set of rows comes from, fixed effects included. The within R-squared (the share of
# the variation left by the fixed effects that the regressors explain) stays in the results files; the paper quotes
# it once, in Section 3.2.
fit_r2 <- function(rows) { values <- unique(rows$r2); stopifnot(length(values) == 1L, is.finite(values)); fmt(values, 3) }
# The range of R-squared over several regressions, for the note of a table whose outcomes are rows.
r2_range <- function(rows) { values <- range(rows$r2); stopifnot(is.finite(values)); sprintf('$R^2$, which includes the fixed effects, lies between %s and %s across the regressions of the table.', fmt(values[1], 3), fmt(values[2], 3)) }
NOTE_R2  <- '$R^2$ includes the fixed effects.'

# The fixed effects and controls are the same in every column of every table, so each note states them in one
# sentence: one for the drop-off regressions (equation 2) and one for the airport-hour regressions (equation 1).
NOTE_SPEC_EVENT <- 'All regressions include airport-specific fixed effects for driver, date, weekday-hour and inbound origin, calendar-hour fixed effects, and flight, weather and inbound-trip controls.'
NOTE_SPEC_HOUR  <- 'All regressions include airport-specific fixed effects for date and weekday-hour, calendar-hour fixed effects, and flight and weather controls.'
# Sentences that the notes of the drop-off tables share.
NOTE_COHORT    <- 'Each observation is a 2011 yellow-taxi drop-off at JFK or LaGuardia with complete receipts for the following twelve hours.'
NOTE_POOLED    <- 'Pooled coefficients average the two airport slopes using their shares of estimation events.'
NOTE_CONTROLS  <- paste('Flight controls include the cancelled or diverted share and scheduled arrivals;',
                        'weather controls include wind, visibility, temperature, precipitation and a missing-precipitation indicator.',
                        'Scheduled arrivals, wind, visibility and temperature enter in levels and squares.',
                        'Inbound-trip controls are duration and distance.')
NOTE_STARS     <- 'One, two and three stars denote two-sided significance at 10, 5 and 1 percent.'
NOTE_INFERENCE <- paste('Parentheses give standard errors clustered by driver and date.', NOTE_STARS)
NOTE_INFERENCE_HOUR <- paste('Parentheses give standard errors clustered by date.', NOTE_STARS)

# A table in the layout of the paper. `columns` is the tabular column specification, `header` the lines above the
# first rule, `body` the lines below it, `notes` the text of the note.
write_table <- function(id, caption, columns, header, body, notes) {
  writeLines(c('\\begin{table}[htbp]\\centering', sprintf('\\caption{%s}\\label{tab:%s}', caption, id),
               '\\small\\setlength{\\tabcolsep}{3pt}', '\\begin{adjustbox}{max width=\\linewidth}',
               sprintf('\\begin{tabular}{%s}\\toprule', columns), header, '\\midrule', body,
               '\\bottomrule\\end{tabular}\\end{adjustbox}', paste0('\\notes{\\textit{Notes.} ', notes, '}'), '\\end{table}'),
             file.path(TABLES, paste0(id, '.tex')))
  say('table written:', id)
}
# A label and n columns of numbers. The space after the label is written out: the columns are flush with the rules
# on both sides (@{}), and without it the longest label would touch the first number.
plain_columns <- function(n) paste0('@{}l@{\\hspace{12pt}}', strrep('r', n), '@{}')

# The table of outcomes by group of mean delay: Table 6 for the main year (script 08) and Table S3 for the second
# year (script S2). The outcomes, the rows and the layout are set once, here, so the two tables cannot differ in
# them; each script supplies the note.
BIN_OUTCOMES <- c('next_same', 'wait_minutes', 'receipts_2', 'receipts_12')
BIN_ROWS     <- c(delay_5_15 = '5--15', delay_15_30 = '15--30', delay_30_60 = '30--60', delay_60_up = '60 or above')
write_bins_table <- function(id, yr, notes) {
  stopifnot(identical(names(BIN_ROWS), DELAY_BINS))
  bins <- read_results('delay_bins', yr)[scope == 'Both']
  per_outcome <- function(f) vapply(BIN_OUTCOMES, f, character(1))
  write_table(id, sprintf('Outcomes by mean delay, %s', yr), plain_columns(4),
    header = tex_row('Delay (min)', 'Same airport, 60 min (pp)', 'Time to pickup (min)', 'First 2 h (USD)', '12 h (USD)'),
    body = c(unlist(lapply(names(BIN_ROWS), function(b) est_rows(BIN_ROWS[[b]], lapply(BIN_OUTCOMES, function(y) bins[outcome == y & term == b])))),
             '\\midrule',
             tex_row('Observations (drop-offs)', per_outcome(function(y) int(bins[outcome == y & term == 'delay_5_15', n]))),
             tex_row('$R^2$', per_outcome(function(y) fit_r2(bins[outcome == y])))),
    notes = notes)
}

# ---- figures ----------------------------------------------------------------------------------------------------------------
# One layout for every figure. Each is saved at the width of the text block and included at \linewidth, so type,
# lines and markers print at the same size in all of them. There are two heights: one for a figure with a single
# panel (Figures 2 and 3) and one for a figure with two panels (Figures 1 and 4). The line charts share the theme,
# the two series colours and the marks: the first series is a solid line with circles, the second a dashed line
# with triangles, so the series can be told apart in black and white as well.
FIGURE_WIDTH   <- 6.5                                    # inches, the width of the text block
FIGURE_HEIGHT  <- c('one panel' = 3.5, 'two panels' = 4.4)
SERIES_COLOURS <- c('#145A79', '#AE4628')
SERIES_SHAPES  <- c(16, 17)
SERIES_LINES   <- c('solid', 'dashed')
theme_paper <- function() {
  ggplot2::theme_bw(base_size = 10) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), panel.grid.major = ggplot2::element_line(colour = 'grey92', linewidth = .3),
                   panel.border = ggplot2::element_blank(), axis.line = ggplot2::element_line(colour = 'black', linewidth = .35),
                   axis.ticks = ggplot2::element_line(colour = 'black', linewidth = .35), axis.text = ggplot2::element_text(colour = 'black'),
                   legend.position = 'bottom', legend.title = ggplot2::element_blank(), legend.key.width = grid::unit(1.1, 'cm'),
                   legend.margin = ggplot2::margin(0, 0, 0, 0), legend.box.spacing = grid::unit(4, 'pt'),
                   strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(hjust = 0, size = 10, colour = 'black'),
                   plot.margin = ggplot2::margin(4, 6, 2, 4))
}
# The scales of a line chart with two series, named in the order of the legend.
series_scales <- function(series) list(
  ggplot2::scale_colour_manual(values = setNames(SERIES_COLOURS, series), breaks = series),
  ggplot2::scale_shape_manual(values = setNames(SERIES_SHAPES, series), breaks = series),
  ggplot2::scale_linetype_manual(values = setNames(SERIES_LINES, series), breaks = series))
save_figure <- function(plot, name, height) {
  file <- file.path(FIGURES, paste0(name, '.pdf'))
  ggplot2::ggsave(file, plot, width = FIGURE_WIDTH, height = height)
  embedded <- embed_fonts(file)
  say('figure written:', name, if (embedded) '(fonts embedded)' else '(fonts NOT embedded: pdftocairo was not found)')
}
# The journal asks that the fonts of a vector figure be embedded in the file. R's pdf device names the font
# (Helvetica) without embedding it. pdftocairo, a program of the poppler tools, writes the same page again with the
# font embedded; nothing else in the figure changes. Where the program is not installed the figure is left as it is.
embed_fonts <- function(file) {
  tool <- Sys.which('pdftocairo')
  if (!nzchar(tool)) return(FALSE)
  out <- tempfile(fileext = '.pdf')
  on.exit(unlink(out))
  done <- system2(tool, c('-pdf', shQuote(file), shQuote(out)), stdout = FALSE, stderr = FALSE) == 0 && file.exists(out) && file.size(out) > 0
  if (!done) stop('pdftocairo could not rewrite ', file)
  file.copy(out, file, overwrite = TRUE)
}
