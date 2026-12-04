# S3_far_weather.R — Supplementary Section S3 (Distant-origin weather and missing arrivals): Table S4. The
#                    estimates for JFK are quoted in Section 3.3 of the paper.
#   Rscript 2_code/analysis/S3_far_weather.R 2011        estimate (the instrument exists for 2011 only)
#   Rscript 2_code/analysis/S3_far_weather.R exhibits    Table S4
#
# In : <PANELS>/event_panel_<year>.rds, far_weather_<year>.rds (build step 12)
# Out: <RESULTS>/far_weather_iv_<year>.csv
#      3_results/tables/iv.tex
#
#   M_ah  missing_n: flights scheduled into the drop-off hour that are not at the airport when it ends
#   Z_ah  exposed_n: far flights scheduled into the hour with bad weather at their origin before departure
#   first stage    M = p Z + X'g + fixed effects + u
#   reduced form   Y = d Z + X'q + fixed effects + v
#   second stage   Y = b M-hat + X'l + fixed effects + e          (two-stage least squares, Z the only instrument)
# X: far flights with unknown origin weather, far flights, scheduled flights and their square, the inbound trip,
# local weather. Fixed effects: driver, date, weekday-hour, origin of the inbound trip. Each airport is estimated
# on its own, so there is no calendar-hour effect: it would absorb everything that varies by hour.
# Standard errors clustered by driver and date. The unit is one more flight missing at the end of its hour,
# which is not the unit of equation (2) (ten more minutes of mean delay).
# The drop-offs with complete twelve-hour receipts, so the receipts and the pickup outcomes share one first stage.
# The results file holds it twice (once with each pair of outcomes); the table has one panel per airport and prints
# it once.
source('2_code/config.R')
source('2_code/analysis/functions.R')
task <- task_arg(years = MAIN_YEAR)
PANELS_S3 <- list('A. Drop-offs with complete twelve-hour receipts' = c('receipts_2', 'receipts_12'),
                  'B. Pickup outcomes, complete-receipts sample'    = c('next_same', 'next_outside'))

if (task != 'exhibits') {
  yr     <- task
  cohort <- merge(read_cohort(yr), read_panel('far_weather', yr), by = c('airport', 'hour_key'))
  X  <- paste(c('unknown_n', 'far_n', 'flights_n', 'I(flights_n^2)', setdiff(CONTROLS, c('scheduled_n', 'scheduled_sq'))), collapse = ' + ')
  FE <- 'driver_id + date + wh + origin'
  one <- function(y, a, stage) {
    formula <- switch(stage,
      'first stage'  = sprintf('missing_n ~ exposed_n + %s | %s', X, FE),
      'reduced form' = sprintf('%s ~ exposed_n + %s | %s', y, X, FE),
      'second stage' = sprintf('%s ~ %s | %s | missing_n ~ exposed_n', y, X, FE))
    model <- feols(as.formula(formula), cohort[airport == a & !is.na(get(y))], vcov = ~ driver_id + date)
    name  <- if (stage == 'second stage') 'fit_missing_n' else 'exposed_n'
    data.table(airport = a, outcome = if (stage == 'first stage') 'missing_n' else y, stage = stage,
               estimate = coef(model)[[name]], se = se(model)[[name]], n = nobs(model), df = degrees_freedom(model, type = 't'),
               within_r2 = if (stage == 'second stage') NA_real_ else unname(r2(model, 'wr2')),
               r2 = if (stage == 'second stage') NA_real_ else unname(r2(model, 'r2')),
               first_stage_F = if (stage == 'first stage') (coef(model)[[name]] / se(model)[[name]])^2 else NA_real_)
  }
  results <- rbindlist(lapply(names(PANELS_S3), function(panel) rbindlist(lapply(AIRPORTS, function(a) {
    outcomes <- PANELS_S3[[panel]]
    cbind(panel = panel, rbind(one(outcomes[1], a, 'first stage'),
                               rbindlist(lapply(outcomes, function(y) rbind(one(y, a, 'reduced form'), one(y, a, 'second stage'))))))
  }))))
  results[, p := 2 * pt(-abs(estimate / se), df)][, stars := stars(p)]
  save_results(results, 'far_weather_iv', yr)
  say('FAR_WEATHER_COMPLETE', yr)
  options(width = 200)
  print(results[, .(panel = substr(panel, 1, 1), airport, outcome, stage, estimate = sprintf('%.3f%s', estimate, stars), se = round(se, 3), first_stage_F = round(first_stage_F, 1), n)])
  print(cohort[, .(events = .N, missing = round(mean(missing_n), 2), exposed = round(mean(exposed_n), 3), events_exposed_pct = round(100 * mean(exposed_n > 0), 1)), by = airport])
}

if (task == 'exhibits') {
  iv <- read_results('far_weather_iv')
  OUTCOMES <- c(receipts_2 = 'First two hours', receipts_12 = 'Twelve hours', next_same = 'Same airport', next_outside = 'Outside')
  AIRPORT_PANELS <- c(JFK = 'A. Drop-offs at JFK', LGA = 'B. Drop-offs at LaGuardia')
  stopifnot(setequal(iv[stage != 'first stage', outcome], names(OUTCOMES)), setequal(iv$airport, names(AIRPORT_PANELS)))
  all_four <- function(value) sprintf('\\multicolumn{4}{c}{%s}', value)             # one entry under the four outcomes
  # One panel per airport. The first stage is the same regression for the four outcomes (one sample), so it is
  # printed once, under all four columns; below it the reduced form and the second stage of each outcome.
  panel_rows <- function(a) {
    first <- unique(iv[airport == a & stage == 'first stage', .(estimate, se, stars, n, r2, first_stage_F)])
    n     <- unique(iv[airport == a, n])
    stopifnot(nrow(first) == 1L, length(n) == 1L)
    cells <- function(stage_name) lapply(names(OUTCOMES), function(y) iv[airport == a & outcome == y & stage == stage_name])
    c(panel_title(5, AIRPORT_PANELS[[a]]),
      sprintf('First stage & %s\\\\', all_four(est_cell(first))), sprintf(' & %s\\\\', all_four(se_cell(first))),
      sprintf('First-stage $F$ & %s\\\\', all_four(fmt(first$first_stage_F, 1))),
      est_rows('Reduced form', cells('reduced form')),
      est_rows('Second stage', cells('second stage')),
      sprintf('Observations (drop-offs) & %s\\\\', all_four(int(n))),
      sprintf('$R^2$, first stage & %s\\\\', all_four(fmt(first$r2, 3))),
      tex_row('$R^2$, reduced form', vapply(cells('reduced form'), function(x) fmt(one_row(x)$r2, 3), character(1))))
  }
  write_table('iv', 'Distant-origin weather and flights missing at hour end, 2011', '@{}l@{\\hspace{12pt}}rr@{\\hspace{12pt}}rr@{}',
    header = c(' & \\multicolumn{2}{c}{Receipts (USD)} & \\multicolumn{2}{c}{Next pickup, 60 min (pp)}\\\\', '\\cmidrule(lr){2-3}\\cmidrule(l){4-5}',
               tex_row('Regression', unname(OUTCOMES))),
    body = unlist(lapply(names(AIRPORT_PANELS), panel_rows)),
    notes = paste('One observation is a 2011 drop-off with complete receipts for the following twelve hours. Each airport is estimated on its own.',
                  'First stage: scheduled flights still missing at the end of the drop-off hour, cancellations and diversions included, per scheduled flight exposed to adverse weather at an origin at least 500 miles (805 km) away. It is one regression for the four outcomes.',
                  'Reduced form: the outcome per exposed flight. Second stage: the outcome per additional flight missing, by two-stage least squares with the exposed flights as the instrument.',
                  'All regressions include fixed effects for driver, date, weekday-hour and inbound origin and no calendar-hour effect.',
                  'Controls are the counts of scheduled flights, of distant-origin flights and of distant-origin flights lacking weather data, scheduled flights squared, and the inbound-trip and weather controls of main Table~\\ref*{tab:matching}.',
                  NOTE_R2, 'The first-stage $F$ is that of the excluded instrument.', NOTE_INFERENCE))
}
