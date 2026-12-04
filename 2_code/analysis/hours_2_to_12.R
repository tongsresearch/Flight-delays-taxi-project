# Section 5.4: receipts after hour two in the severe-delay group.
# Run from the project root: Rscript 2_code/analysis/hours_2_to_12.R 2011
source("2_code/config.R")
source("2_code/analysis/functions.R")
year <- task_arg(years = MAIN_YEAR, exhibits = FALSE)
output <- file.path(RESULTS, "hours_2_to_12_2011.csv")

cohort <- add_delay_bins(read_cohort(year))
stopifnot(all(is.finite(cohort$receipts_late)),
          max(abs(cohort$receipts_late - (cohort$receipts_12 - cohort$receipts_2))) < 1e-7)

longest_bin <- tail(DELAY_BINS, 1)
fit <- estimate_event(cohort, "receipts_late", "bins",
                      regressors = c(DELAY_BINS, "cancel10"),
                      terms = setNames(list(longest_bin), longest_bin))
result <- fit[scope == "Both", .(term, scope, estimate, se, df, p, n)]

# The outcome is the difference on the same observations. Its direct regression
# incorporates the covariance between the coefficients at two and twelve hours.
table6 <- read_results("delay_bins", year)[term == longest_bin & scope == "Both"]
early <- table6[outcome == "receipts_2"]
twelve <- table6[outcome == "receipts_12"]
stopifnot(nrow(early) == 1L, nrow(twelve) == 1L, nrow(result) == 1L,
          result$n == early$n, result$n == twelve$n,
          abs(result$estimate - (twelve$estimate - early$estimate)) < 1e-8)
result[, `:=`(reference = "mean delay under 5 minutes",
              outcome = "receipts from 2 through 12 hours after drop-off",
              estimate_2h = early$estimate, estimate_12h = twelve$estimate,
              lower_95 = estimate - qt(.975, df) * se,
              upper_95 = estimate + qt(.975, df) * se)]
fwrite(result, output)
print(result)
