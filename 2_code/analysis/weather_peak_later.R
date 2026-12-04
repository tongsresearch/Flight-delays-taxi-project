# Section 7: receipts between hours two and twelve by next pickup, weather and commuting period.
# Run from the project root: Rscript 2_code/analysis/weather_peak_later.R 2011
source("2_code/config.R")
source("2_code/analysis/functions.R")
year <- task_arg(years = MAIN_YEAR, exhibits = FALSE)
output <- file.path(RESULTS, "weather_peak_later_2011.csv")

cohort <- with_weather_groups(read_cohort(year))
add_pickup_path(cohort, year)
paths <- cohort[!is.na(path)]
rm(cohort)
invisible(gc())
stopifnot(all(is.finite(paths$receipts_late)),
          max(abs(paths$receipts_late - (paths$receipts_12 - paths$receipts_2))) < 1e-8)

# Keep all four weather-by-period groups in the original Panel B regression.
# Report off-peak slopes for each pickup group and their direct contrasts.
terms <- list()
for (group in c("off_ordinary", "off_bad")) {
  same <- setNames(1, paste0("same:delay10_", group))
  city <- setNames(1, paste0("city:delay10_", group))
  terms[[paste(group, "same")]] <- same
  terms[[paste(group, "city")]] <- city
  terms[[paste(group, "gap")]] <- c(same, -city)
}
terms[["off_bad minus off_ordinary"]] <- c(terms[["off_bad gap"]], -terms[["off_ordinary gap"]])
fit <- estimate_paths(paths, "receipts_late", WEATHER_REGRESSORS, terms)

# For the same observations and design, the new slope must equal the slope
# on twelve-hour receipts minus the slope on two-hour receipts. Only the
# direct fit supplies the standard errors for this interval.
published <- read_results("commuting_paths", year)[term %in% names(terms)]
checks <- dcast(published, term + n + same_n + city_n + df ~ outcome, value.var = "estimate")
keys <- c("term", "n", "same_n", "city_n", "df")
result <- merge(fit[, .(term, outcome, estimate, se, p, df, n, same_n, city_n)], checks, by = keys)
stopifnot(nrow(result) == length(terms),
          max(abs(result$estimate - (result$receipts_12 - result$receipts_2))) < 1e-7)
result[, `:=`(lower_95 = estimate - qt(.975, df) * se, upper_95 = estimate + qt(.975, df) * se)]
setcolorder(result, c("outcome", "term", "estimate", "se", "p", "lower_95", "upper_95"))
fwrite(result, output)
print(result)
