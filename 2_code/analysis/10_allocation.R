# 10_allocation.R — Section 6.2 (Who collects the additional airport fares?): Table 8.
#   Rscript 2_code/analysis/10_allocation.R 2011        estimate
#   Rscript 2_code/analysis/10_allocation.R exhibits    Table 8 (reads the results of script 04 for its note)
#
# In : <PANELS>/ledger_<year>.rds, ledger_present_<year>.rds, airport_hours_<year>.rds, flight_hours_<year>.rds
# Out: <RESULTS>/ledger_<year>.csv
#      3_results/tables/ledger.tex
#
# Equation (1) (see functions.R) for every class of pickup, each class with its own slopes. The classes share the
# hours, the regressors and the fixed effects, so each class is one run of equation (1), and a sum of slopes
# across classes has the standard error, clustered by date, that a single stacked regression would give:
# the contributions of the classes are added day by day before they are squared (see joint_hours below).
# The share of a group G of (class, k) cells in the business that comes back in hours 2 to 5,
#     s_G = sum over G of b[class, k]  /  sum over all classes and k = 2..5 of b[class, k],
# every b being the equal-weight average of the two airports. Its standard error is by the delta method and keeps
# the covariance of numerator and denominator.
#
# The classes (build step 11). Every pickup at the airport is in one class, by its driver's previous record:
#   j0..j6     the previous trip ended at this airport, j clock hours before the pickup
#   e0..e6     the previous trip ended elsewhere, j clock hours before the pickup (the driver arrived empty)
#   start      no previous record within six clock hours;     unlocated   the previous record is not located
# A pickup k hours after the scheduled hour whose driver's previous trip ended j clock hours before the pickup was
# last seen at relative hour r = k - j:  r <= 1 by one hour after the scheduled hour;  r >= 2 later than that.
# In the results file (the table prints the subtotal C inside its panel B, and D as its panel C):
#   A  hours 2-5, all pickups                     B  that business by the driver's previous record (six groups)
#   C  the two groups whose previous drop-off was in hour +2 or later, together
#   D  drivers who dropped off at this airport between two hours before and one hour after the scheduled hour,
#      wherever they went in between (seen: a drop-off or a pickup there). They overlap the groups of B.
# ordinary_share: the same group's share of all pickups in an ordinary hour (sample means in place of slopes).
source('2_code/config.R')
source('2_code/analysis/functions.R')
task <- task_arg()
RETURN <- 2:5

if (task != 'exhibits') {
  yr <- task
  J <- paste0('j', 0:6); E <- paste0('e', 0:6); CLASSES <- c(J, E, 'unlocated', 'start')
  seen_at <- function(prefix, rule) CJ(j = 0:6, k = RETURN)[rule(k - j), .(class = paste0(prefix, j), k)]
  GROUPS <- list(
    'Previous drop-off here, by hour +1'                     = seen_at('j', function(r) r <= 1),
    'Previous drop-off here, from hour +2 on'                = seen_at('j', function(r) r >= 2),
    'Arrived empty; previous drop-off from hour +2 on'       = seen_at('e', function(r) r >= 2),
    'Arrived empty; previous drop-off by hour +1'            = seen_at('e', function(r) r <= 1),
    'No previous record within six clock hours'              = CJ(class = 'start', k = RETURN),
    'Previous record not located'                            = CJ(class = 'unlocated', k = RETURN))

  hours   <- read_panel('airport_hours', yr)[, c('airport', 'hour_key', 'date', 'wh', CONTROLS_HOUR), with = FALSE]
  ledger  <- read_panel('ledger', yr)
  present <- read_panel('ledger_present', yr)
  add_hours_around(hours, yr, K_SET)

  # Equation (1) for several outcomes on the same hours. Returns a function that gives, for weights L (one row per
  # slope, one column per outcome), the estimate sum(L * slopes) and its standard error clustered by date.
  joint_hours <- function(wide, outcomes) {
    slopes <- paste(sprintf('airport:%s', c(hours_around(K_SET), CONTROLS_HOUR)), collapse = ' + ')
    fits <- lapply(outcomes, function(y) feols(as.formula(sprintf('%s ~ %s | %s', y, slopes, FIXED_EFFECTS_HOUR)), wide, vcov = ~ date, demeaned = TRUE))
    first <- fits[[1]]
    X <- first$X_demeaned[, names(coef(first))]                  # the regressors with the fixed effects taken out
    B <- sapply(fits, coef);  colnames(B) <- outcomes            # slopes: one column per outcome
    U <- sapply(fits, resid)                                     # residuals: one column per outcome
    day <- wide[obs(first)]$date
    bread <- solve(crossprod(X))
    by_day <- function(L) rowsum(rowSums((X %*% bread %*% L) * U), day)    # each day's contribution to sum(L * B)
    # the small-sample factor fixest applies to equation (1), read off one slope of the first outcome
    one <- matrix(0, nrow(B), ncol(B), dimnames = dimnames(B)); one[1, 1] <- 1
    factor <- vcov(first)[1, 1] / sum(by_day(one)^2)
    check <- one; check[1, 1] <- 0; check[2, 2] <- 1                         # another slope of another outcome agrees with fixest
    stopifnot(abs(sqrt(factor * sum(by_day(check)^2)) / se(fits[[2]])[2] - 1) < 1e-6)
    list(B = B, n = nobs(first), df = degrees_freedom(first, type = 't'), used = wide[obs(first)],
         combination = function(L) c(estimate = sum(L * B), se = sqrt(factor * sum(by_day(L)^2))),
         ratio = function(top, bottom) {                         # top / bottom, delta method
           a <- sum(top * B); t0 <- sum(bottom * B)
           c(estimate = a / t0, se = sqrt(factor * sum(by_day(top / t0 - a * bottom / t0^2)^2)))
         })
  }
  row <- function(panel_label, y, term, level, share = c(estimate = NA, se = NA), ordinary = NA_real_)
    data.table(panel = panel_label, outcome = y, term = term, estimate = level[['estimate']], se = level[['se']],
               share = share[['estimate']], share_se = share[['se']], ordinary_share = ordinary)

  results <- rbindlist(lapply(c('pickups', 'receipts'), function(y) {
    # one row per airport-hour: the outcome of every class, of the hour as a whole, and of the drivers present around hour t-k
    wide <- dcast(ledger, airport + hour_key ~ class, value.var = y)
    wide[, all := rowSums(.SD), .SDcols = CLASSES]
    flags <- dcast(present, airport + hour_key ~ k, value.var = paste0(c('dropped_', 'seen_'), y))
    setnames(flags, sub(paste0('_', y), '', names(flags)))       # dropped_2 .. dropped_5, seen_2 .. seen_5
    wide <- merge(merge(wide, flags, by = c('airport', 'hour_key')), hours, by = c('airport', 'hour_key'))
    outcomes <- c(CLASSES, 'all', paste0('dropped_', RETURN), paste0('seen_', RETURN))
    fit <- joint_hours(wide, outcomes)
    weights <- function(set) {                                  # set: outcome and k; equal weight on the two airports
      L <- matrix(0, nrow(fit$B), ncol(fit$B), dimnames = dimnames(fit$B))
      for (i in seq_len(nrow(set))) for (a in AIRPORTS)
        L[sprintf('airport%s:%s', a, around('delay10', set$k[i])), set$class[i]] <- 1 / length(AIRPORTS)
      L
    }
    returning <- weights(CJ(class = CLASSES, k = RETURN)); all_returning <- weights(data.table(class = 'all', k = RETURN))
    # the classes add up to the hour: the same business, counted class by class or all at once
    stopifnot(abs(sum(returning * fit$B) - sum(all_returning * fit$B)) < 1e-6)
    means <- fit$used[, lapply(.SD, mean), by = airport, .SDcols = outcomes][, lapply(.SD, mean), .SDcols = outcomes]   # mean per hour, airports equal
    ordinary <- function(set) sum(unlist(means)[set$class]) / (length(RETURN) * means$all)
    group <- function(panel_label, term, set) row(panel_label, y, term, fit$combination(weights(set)), fit$ratio(weights(set), returning), ordinary(set))
    flagged <- function(who) data.table(class = paste0(who, '_', RETURN), k = RETURN)                                   # flag k is read k hours after
    out <- rbind(row('A', y, 'Hours 2-5 after, all pickups', fit$combination(returning)),
                 rbindlist(lapply(names(GROUPS), function(g) group('B', g, GROUPS[[g]]))),
                 group('C', 'Previous drop-off from hour +2 on (rows 2 and 3)', rbind(GROUPS[[2]], GROUPS[[3]])),
                 group('D', 'Dropped off here from hour -2 to hour +1', flagged('dropped')),
                 group('D', 'Dropped off or picked up here from hour -2 to hour +1', flagged('seen')))
    stopifnot(abs(out[panel == 'B', sum(estimate)] - out[panel == 'A', estimate]) < 1e-5, abs(out[panel == 'B', sum(share)] - 1) < 1e-7)   # the six groups are all of it
    out[, `:=`(n = fit$n, df = fit$df)]
  }))
  results[, p := 2 * pt(-abs(estimate / se), df)][, stars := stars(p)]
  results[, `:=`(share_low = share - qt(.975, df) * share_se, share_high = share + qt(.975, df) * share_se)]
  save_results(results, 'ledger', yr)

  say('ALLOCATION_COMPLETE', yr)
  options(width = 250)
  print(results[, .(panel, outcome, term = substr(term, 1, 52), estimate = sprintf('%.3f%s', estimate, stars), se = round(se, 3),
                    share = round(100 * share, 1), low = round(100 * share_low, 1), high = round(100 * share_high, 1),
                    ordinary = round(100 * ordinary_share, 1), n)], nrows = 200)
}

if (task == 'exhibits') {
  ledger <- read_results('ledger')
  # Two table rows for one group of drivers. For pickups and then for receipts: the additional amount with its
  # standard error below it, the group's share of the additional amount with its 95 percent interval below it,
  # and the group's usual share. For all drivers both shares are 100 percent by construction.
  shown <- character()
  group_rows <- function(label, t) {
    shown <<- c(shown, t)
    cells <- lapply(c('pickups', 'receipts'), function(y) {
      x <- one_row(ledger[term == t & outcome == y])
      everyone <- is.na(x$share)
      list(top   = c(est_cell(x), if (everyone) '100.0' else sprintf('%.1f', 100 * x$share), if (everyone) '100.0' else fmt(100 * x$ordinary_share, 1)),
           below = c(se_cell(x),  if (everyone) '' else sprintf('[%.1f, %.1f]', 100 * x$share_low, 100 * x$share_high), ''))
    })
    c(tex_row(label, cells[[1]]$top, cells[[2]]$top), tex_row('', cells[[1]]$below, cells[[2]]$below))
  }
  indent  <- function(label) paste0('\\quad ', label)
  heading <- function(label) sprintf('\\multicolumn{7}{@{}l}{%s}\\\\', label)                 # a line that only names the rows below it
  body <- c(
    panel_title(7, 'A. All drivers'),
    group_rows('All airport pickups',                    'Hours 2-5 after, all pickups'),
    panel_title(7, 'B. By where and when the driver\'s previous trip ended'),
    heading('Previous trip ended in hour $+1$ or earlier'),
    group_rows(indent('At this airport'),                'Previous drop-off here, by hour +1'),
    group_rows(indent('Elsewhere'),                      'Arrived empty; previous drop-off by hour +1'),
    heading('Previous trip ended in hour $+2$ or later'),
    group_rows(indent('At this airport'),                'Previous drop-off here, from hour +2 on'),
    group_rows(indent('Elsewhere'),                      'Arrived empty; previous drop-off from hour +2 on'),
    group_rows(indent('At this airport or elsewhere'),   'Previous drop-off from hour +2 on (rows 2 and 3)'),
    group_rows('No trip in the previous six clock hours', 'No previous record within six clock hours'),
    group_rows('Previous trip not located',              'Previous record not located'),
    panel_title(7, 'C. By recorded pickups and drop-offs at this airport in hours $-2$ to $+1$'),
    group_rows('Dropped off here',                       'Dropped off here from hour -2 to hour +1'),
    group_rows('Dropped off or picked up here',          'Dropped off or picked up here from hour -2 to hour +1'))
  stopifnot(setequal(ledger$term, shown), !anyDuplicated(shown))                                   # every group of the results file, once
  total <- read_results('airport_hours')[shock == 'delay10']
  n <- unique(ledger$n); stopifnot(length(n) == 1L)
  write_table('ledger', 'Allocation of the additional airport pickups and receipts in hours 2--5 after a delayed hour, 2011', '@{}lrrr@{\\hspace{11pt}}rrr@{}',
    header = c(' & \\multicolumn{3}{c}{Airport pickups} & \\multicolumn{3}{c}{Receipts (USD)}\\\\', '\\cmidrule(lr){2-4}\\cmidrule(l){5-7}',
               ' &  & Share of & Usual &  & Share of & Usual\\\\',
               'Drivers & Additional & additional & share & Additional & additional & share\\\\'),
    body = c(body, '\\midrule',
             sprintf('\\multicolumn{4}{@{}l}{Observations (airport-hours)} & \\multicolumn{3}{r@{}}{%s}\\\\', int(n))),
    notes = paste('One observation is an airport in a clock hour; hour 0 is the scheduled arrival hour whose delay is measured.',
                  'Additional is the change in airport pickups, or in their fares and recorded tips, summed over hours $+2$ through $+5$, per ten additional minutes of mean delay in hour 0. It sums coefficients from the airport-hour regression, estimated separately for pickups classed by the driver\'s previous record, with the airports weighted equally.',
                  'Share of additional divides it by the Panel A total; brackets give the 95 percent delta-method interval. Usual share is the same ratio with mean pickups, or receipts, per hour in place of the coefficients. Both are in percent.',
                  'A category whose share of additional exceeds its usual share collects more of the returning business than of ordinary business.',
                  'Panel B assigns each pickup to one category by where and in which hour the driver\'s immediately preceding trip ended; a driver whose previous trip ended elsewhere reached the airport without a passenger. The row for this airport or elsewhere adds the two rows above it; the other six rows sum to Panel A.',
                  'Panel C uses the driver identifier to find drivers with a drop-off, or with a drop-off or a pickup, at this airport in hours $-2$ through $+1$, whatever they did in between. They also appear in Panel B.',
                  NOTE_SPEC_HOUR, sprintf('Controls follow Table~\\ref{tab:airport}. $R^2$, which includes the fixed effects, is %s for the regression of all pickups and %s for that of all receipts.', fit_r2(total[outcome == 'pickups']), fit_r2(total[outcome == 'receipts'])),
                  NOTE_INFERENCE_HOUR))
}
