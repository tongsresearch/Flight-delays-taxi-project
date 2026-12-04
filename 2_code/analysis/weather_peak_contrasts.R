# Section 7: formal contrasts for weather and commuting-period groups in Table 9.
# Run from the project root: Rscript 2_code/analysis/weather_peak_contrasts.R 2011
source("2_code/config.R")
source("2_code/analysis/functions.R")
year <- task_arg(years = MAIN_YEAR, exhibits = FALSE)

horizons <- c('receipts_2', 'receipts_12')
cohort <- with_weather_groups(read_cohort(year))

# Group weights apply to delay slopes in Panel A and same-airport minus city
# delay slopes in Panel B. Each project estimation function supplies its
# original airport weights and driver/date-clustered coefficient covariance.
comparisons <- list(
  'adverse peak minus ordinary off-peak' = c(peak_bad = 1, off_ordinary = -1),
  'weather by peak interaction' = c(peak_bad = 1, peak_ordinary = -1,
                                   off_bad = -1, off_ordinary = 1)
)
group_weights <- setNames(lapply(WEATHER_GROUPS, function(g) setNames(1, g)), WEATHER_GROUPS)

check_against_table <- function(rows, published, check_terms) {
  keys <- c('outcome', 'term')
  checked <- merge(rows[term %in% check_terms], published[term %in% check_terms],
                   by = keys, suffixes = c('', '_published'))
  stopifnot(nrow(checked) == length(horizons) * length(check_terms),
            all(checked$n == checked$n_published), all(checked$df == checked$df_published),
            max(abs(checked$estimate - checked$estimate_published)) < 1e-7,
            max(abs(checked$se - checked$se_published)) < 1e-7)
}
write_contrasts <- function(rows, panel) {
  output <- rows[term %in% names(comparisons), .(outcome, term, estimate, se, p, n, df)]
  fwrite(output, file.path(RESULTS, sprintf('weather_peak_panel_%s_%s.csv', panel, year)))
  print(output)
}

airport_terms <- lapply(c(group_weights, comparisons), function(weights) {
  w <- setNames(weights, paste0('delay10_', names(weights)))
  list(JFK = w, LGA = w)
})
all_dropoffs <- rbindlist(lapply(horizons, function(y) {
  estimate_event(cohort, y, 'A', regressors = WEATHER_REGRESSORS, terms = airport_terms)[scope == 'Both']
}))
check_against_table(all_dropoffs, read_results('commuting_peak')[scope == 'Both'], WEATHER_GROUPS)
write_contrasts(all_dropoffs, 'A')

add_pickup_path(cohort, year)
paths <- cohort[!is.na(path)]
rm(cohort)
invisible(gc())
names(group_weights) <- paste(names(group_weights), 'gap')
path_terms <- lapply(c(group_weights, comparisons), function(weights) {
  terms <- paste0('delay10_', names(weights))
  c(setNames(weights, paste0('same:', terms)), setNames(-weights, paste0('city:', terms)))
})
path_gaps <- rbindlist(lapply(horizons, function(y) {
  estimate_paths(paths, y, WEATHER_REGRESSORS, path_terms)
}))
check_against_table(path_gaps, read_results('commuting_paths'), names(group_weights))
write_contrasts(path_gaps, 'B')
