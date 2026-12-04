# Section 3.3: gate-arrival timing and taxi pickups in the three preceding hours.
# Run from the project root: Rscript 2_code/analysis/gate_timing.R 2011
source("2_code/config.R")
source("2_code/analysis/functions.R")
year <- task_arg(years = MAIN_YEAR, exhibits = FALSE)
output <- file.path(RESULTS, "gate_timing_2011.csv")

hours <- read_panel("airport_hours", year)
flight_hours <- read_panel("flight_hours", year)
add_hours_around(hours, year, K_SET)

# Match actual gate counts before selecting the regression sample. An adjacent
# hour can contain arriving flights even when it is outside the paired hours.
gate_controls <- sprintf("actual_gate_lag%d", 0:4)
for (j in 0:4) {
  shifted <- flight_hours[, .(airport, hour_key = hour_key + j, landings)]
  hours[shifted, on = .(airport, hour_key), (gate_controls[j + 1L]) := i.landings]
}
main_regressors <- hours_around(K_SET)
adjusted <- c(main_regressors, gate_controls)
used_rows <- function(regressors) {
  slopes <- paste0("airport:", c(regressors, CONTROLS_HOUR))
  formula <- as.formula(paste("pickups ~", paste(slopes, collapse = " + "), "|", FIXED_EFFECTS_HOUR))
  obs(feols(formula, hours, vcov = ~date))
}
used <- used_rows(main_regressors)
stopifnot(identical(used, used_rows(adjusted)))
keys <- hours[used, .(airport, hour_key)]
stopifnot(!anyDuplicated(keys))

terms <- setNames(lapply(-3:-1, function(k) around("delay10", k)), sprintf("k = %d", -3:-1))
terms[["hours before, summed"]] <- around("delay10", -3:-1)
held <- estimate_hours(hours, "pickups", adjusted, terms)[,
  .(quantity = "pickups holding actual gate arrivals fixed", term, estimate, se, n)]
stopifnot(all(held$n == nrow(keys)))

# Use the scheduled airport/hour to select eligible flights, then compare their
# actual and scheduled clock hours (which need not be an hour apart in minutes).
flights <- as.data.table(readRDS(year_dir(year, "flights.rds")))[arrived == TRUE]
flights[, hour_key := floor(scheduled_utc / HOUR)]
kept <- flights[keys, on = .(airport, hour_key), nomatch = NULL]
offset <- floor(kept$arrived_utc / HOUR) - kept$hour_key
stopifnot(!anyNA(offset))
counts <- data.table(quantity = "valid gate arrivals",
  term = c("all", "one clock hour early", "two or more clock hours early", "percent one clock hour early"),
  estimate = c(length(offset), sum(offset == -1), sum(offset <= -2), 100 * mean(offset == -1)),
  se = NA_real_, n = length(offset))
fwrite(rbindlist(list(held, counts)), output)
