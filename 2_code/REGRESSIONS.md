# The panels and the regressions

What each table of the paper is estimated on, with which equation, and why the equation is written that
way. The rules that produce the data are in [DATA_CLEANING.md](DATA_CLEANING.md); the scripts are listed
in [README.md](README.md). Estimators: `analysis/functions.R`.

## 1. The panels

| Panel (`5_built_data/panels/`) | One row is | Rows, 2011 / 2012 | Built by | Read by (analysis script) |
|---|---|---|---|---|
| `flight_hours_<year>.rds` | an airport in a clock hour, every hour of the year | 17,520 / 17,568 | step 7 | 04, 09, 10 (the hours around) |
| `event_panel_<year>.rds` | a taxi drop-off at JFK or LaGuardia in the sample | 2,859,388 / 2,729,285 | step 9 | every drop-off regression |
| `labour_<year>.rds` | a drop-off with complete twelve-hour receipts | 2,652,834 / 2,448,407 | step 10 | 06 (remaining shift) |
| `airport_hours_<year>.rds` | an airport in a clock hour of the sample | 12,886 / 12,252 | step 11 | 01, 02, 04, 10 |
| `ledger_<year>.rds` | an airport-hour and a class of pickup (16 classes) | 206,176 / 196,032 | step 11 | 10 |
| `ledger_present_<year>.rds` | an airport-hour and k = 2..5 | 51,544 / 49,008 | step 11 | 10 |
| `far_weather_2011.rds` | an airport in a clock hour of 2011 | 17,520 | step 12 | S3 |
| `next_pickup_regions_<year>.rds` | a drop-off of the sample | as the event panel | step 13 | 07, 11 (borough of the next pickup) |
| `next_pickup_zones_<year>.rds` | an airport and a taxi zone | 520 | step 13 | 01 (Figure 1) |

Two other built files are read: `5_built_data/<year>/flights.rds` (one row per scheduled flight) by script 01, and,
by script 12 only, `5_built_data/<year>/events/` and `5_built_data/<year>/trip_table/`.

The driver regressions of the paper start from one cohort in both years.

- **Eligible drop-offs:** every row of the event panel. Read for Table 1, for the check of entry into the
  cohort (script 03), for Figure 1, and for the matching results on all eligible drop-offs that the replication
  files report (script S2).
- **Complete-receipts cohort** (`earnings == TRUE`): the drop-offs whose receipts are complete for twelve
  hours (rule F: every trip that starts in the twelve hours can be counted). 92.8% of the eligible drop-offs
  in 2011, 89.7% in 2012. Used for every drop-off regression of the paper, retaining drop-offs with no later
  pickup.

An outcome that is missing for a drop-off (for example the time to the next pickup, when the next record is
not located) leaves that drop-off out of that regression only; n is reported with every estimate.

## 2. Equation (2): the drop-off regression

For event e — driver i drops a passenger at airport a in clock hour h:

    Y_e = b_a D_ah + c_a C_ah + X_e' g_a
          + driver x airport + date x airport + weekday-hour x airport + origin x airport + calendar hour + e_e

| Symbol | Variable | Meaning |
|---|---|---|
| D_ah | `delay10` | mean delay of the flights scheduled to arrive at a in h that did arrive, early arrivals counted as zero, in units of 10 minutes |
| C_ah | `cancel10` | share of the flights scheduled into h that were cancelled or diverted, in units of 10 percentage points |
| X_e | controls | scheduled flights and their square; minutes and miles of the trip into the airport; wind, visibility, temperature with squares; precipitation and the indicator that it was not reported |

| Choice | What | Why |
|---|---|---|
| Slopes by airport | every slope and every fixed effect except the calendar hour is specific to the airport | JFK and LaGuardia differ in distance to Manhattan, queueing rules and the flat fare; one slope for both would be an average with unknown weights |
| "Both" (printed as Pooled) | the two airport slopes weighted by each airport's share of the events the regression used | so that the pooled number is the average effect over drop-offs |
| Driver x airport | | compares the same driver's drop-offs at the same airport |
| Date x airport | | removes everything common to an airport's day: storms, holidays, events; identification comes from hours within a day |
| Weekday-hour x airport | 168 cells per airport | the airport's weekly timetable of flights and of taxi demand |
| Origin x airport | pickup place of the trip into the airport | where the driver came from predicts where he goes back to |
| Calendar hour | one effect per clock hour, common to both airports | citywide conditions of that hour (weather, traffic, demand); the delay effect is identified from the two airports differing within the hour |
| Clustering | by driver and by date (two-way) | a driver's events are correlated; all events of a day share the day's flights |
| Inference | t distribution, degrees of freedom = dates - 1 (363 in 2011, 349 in 2012) | the smaller cluster dimension |

Stars: *** p < 0.01, ** p < 0.05, * p < 0.10.

The coefficient b is a conditional association. Delay in an hour is correlated with delay in the hours
around it, and airport pickups already fall before the delayed hour, so b is not read as the effect of an
unexpected shock.

## 3. Equation (1): the airport-hour regression

For airport a in clock hour t:

    Y_at = sum_k b_ak D_a,t-k + sum_k c_ak C_a,t-k + X_at' g_a
           + date x airport + weekday-hour x airport + calendar hour + u_at

k runs from -3 to 12. b_ak is the change in the outcome k hours **after** an hour with ten more minutes of
delay (k < 0: before). Controls: scheduled flights and their square, weather. Standard errors clustered by
date. A reported number is the equal-weight average of the two airports of a sum of slopes (for example
k = 2..5), with the standard error from the full covariance matrix. Of the 12,886 airport-hours of 2011,
12,874 have all sixteen hours within the year and enter (12,238 of 12,252 in 2012).

*Hours around without flights (rule R1):* the delay of an hour with no arrival is not defined. It enters
as zero together with an indicator, so that it is never read as a measured zero.

## 4. The allocation of the business that comes back (Table 8)

Every airport pickup belongs to one of 16 classes by where its driver's previous record ended (rule H4).
Equation (1) is estimated for each class. Because the classes add up to the hour, their slopes add up
to the slope of Table 2. The share of a group G of classes in the business that comes back in hours 2 to 5 is

    s_G = sum over G of b[class, k]  /  sum over all classes and k = 2..5 of b[class, k]

Its standard error is by the delta method, with numerator and denominator estimated jointly (clustered by
date across classes). Checked in the code: the joint standard error equals the one fixest reports for a
single class.

How the table prints the rows of `ledger_<year>.csv` (hour 0 is the scheduled hour; r is the hour in which the
driver's previous trip ended, relative to it):

| Row of Table 8 | In the results file (panel, term) |
|---|---|
| A. All airport pickups | A, `Hours 2-5 after, all pickups` |
| B. Previous trip ended in hour +1 or earlier: at this airport | B, `Previous drop-off here, by hour +1` (r <= 1) |
| B. Previous trip ended in hour +1 or earlier: elsewhere | B, `Arrived empty; previous drop-off by hour +1` (r <= 1) |
| B. Previous trip ended in hour +2 or later: at this airport | B, `Previous drop-off here, from hour +2 on` (r >= 2) |
| B. Previous trip ended in hour +2 or later: elsewhere | B, `Arrived empty; previous drop-off from hour +2 on` (r >= 2) |
| B. Previous trip ended in hour +2 or later: at this airport or elsewhere | C, the sum of the two rows above |
| B. No trip in the previous six hours | B, `No previous record within six clock hours` |
| B. Previous trip not located | B, `Previous record not located` |
| C. Dropped off here (hours -2 to +1) | D, `Dropped off here from hour -2 to hour +1` |
| C. Dropped off or picked up here (hours -2 to +1) | D, `Dropped off or picked up here from hour -2 to hour +1` |

"Share of additional" is the column `share` (with `share_low`, `share_high`), "Usual share" the column
`ordinary_share`. For all airport pickups both are 100 percent by construction, and the table prints 100.0.

## 5. Table by table

| Exhibit | Script | Equation | Sample | Outcomes | Reported |
|---|---|---|---|---|---|
| Figure 1 | `01_setting.R` | none | all eligible drop-offs with a located next pickup within twelve hours | the taxi zone of that pickup | counts by airport and zone |
| Table 1 | `02_sample.R` | none | eligible drop-offs; the cohort; airport-hours | the variables of the paper | counts; n, mean, sd, percentiles |
| Table 2, Figure 2 | `04_airport_hours.R` | (1) | airport-hours | pickups, landings, receipts; tip per card trip | each k; sums before / scheduled hour / hour 1 / hours 2-5 / hours 6-12 / window |
| Table 3 | `05_next_pickup.R` | (2) | A: cohort with a located next trip; B: cohort | 0/100 indicators of where the next pickup is: no time limit; within 60 minutes | b, c by scope |
| Table 4, Figure 3 | `06_receipts.R` | (2) | cohort | receipts 0-2 h, 2-12 h, 0-12 h; by place of pickup; any trip, trips, receipts per trip; hour by hour | b, c by scope |
| Table 5 | `07_pickup_paths.R` | (2) for two paths together | cohort, next pickup within twelve hours at the same airport or in the five boroughs outside both airports | citywide receipts over two and twelve hours | slope of each path, and their difference with the joint covariance |
| Table 6, Figure 4 | `08_long_delays.R` | (2) with delay in bins | cohort | same-airport pickup, minutes to the next pickup, receipts; no pickup within twelve hours | bin effects against hours under five minutes; raw means for Figure 4 |
| Table 7 | `09_disruptions.R` | (1) | airport-hours | landings, pickups | the delay and the cancelled-share terms of the regression of Table 2 |
| Table 8 | `10_allocation.R` | (1) by class | airport-hours x class | pickups, receipts by class | level, share with interval, share in an ordinary hour |
| Table 9 | `11_weather_peak.R` | (2) with slopes by group | cohort; the two paths of Table 5 | receipts over two and twelve hours | group slopes; path gaps and their contrasts |
| Table S1 | `S1_descriptives.R` | none | cohort and airport-hours, both years | | mean, sd |
| Table S2 | `S2_second_year.R` | — | results of scripts 04 to 07, 10 and 11, both years | | each year; equality tests; the six prespecified outcomes |
| Table S3 | `S2_second_year.R` | — | results of script 08 for 2012; the shares of the delay groups in both years | the four outcomes of Table 6 | bin effects against hours under five minutes |
| Table S4 | `S3_far_weather.R` | 2SLS | cohort of 2011, by airport | receipts, next pickup | first stage, reduced form, second stage |
| Table S5 | `S4_welfare.R` | none | results of scripts 04 and 10 | | usual-share benchmark; assumed waiting costs |

### Why each outcome is defined as it is

- **Next pickup within 60 minutes (Table 3B).** Six exclusive classes that add up to 100 (rule D3). An
  event with no pickup in the hour is a zero in every located class and a 100 in `none`; nothing is
  dropped, so a fall in "same airport" not matched by a rise elsewhere shows up as more `none`.
- **Next pickup with no time limit (Table 3A).** Uses only the events whose next record can be located,
  because the place of an unlocated record is not known.
- **Receipts (Table 4).** Fare + tip of the trips that *start* in the period. Zero if there is none
  (a true zero); missing if a trip of the period cannot be counted. Tolls and taxes are not income.
  The night and peak-hour surcharges are left out as well (rule F1); `12_measurement.R` adds them.
- **Recovery test (Section 5.2).** If a share q of the early loss were made up later, the slope of
  `receipts_late + q x receipts_2` would be zero. One regression per q; no ratio of two estimates.
- **Remaining shift (Section 5.2).** A shift ends at the driver's last record before a gap of six hours (rule L1).
- **The two paths (Tables 5 and 9).** The place of the driver's immediately next pickup within twelve hours:
  the airport of the drop-off, or one of the five boroughs outside both airports. Every slope and fixed effect
  is specific to the path; the two paths are estimated together so that the difference between their slopes
  has a standard error (drivers and dates are common to both). The path is observed after the delay and can
  respond to it, so the difference describes realized paths.
- **Tips (Table S5).** Card trips only: cash tips are not recorded.

### The checks quoted in the text

| Section | Script | Specification | Question |
|---|---|---|---|
| 3.3 | `03_identification.R`, A | no calendar-hour effect | how much of the association is common to the two airports in the hour? |
| 3.3 | `03_identification.R`, B | outcome: minutes, miles and speed of the trip into the airport; the two inbound-trip controls left out | does delay pick up road or demand conditions of the hour? |
| 3.3 | `03_identification.R`, C | outcome: 0/100 for complete twelve-hour receipts, on all eligible drop-offs | does delay predict which drop-offs enter a cohort defined by later records? |
| 3.3 | `gate_timing.R` | Equation (1) with counts of actual domestic gate arrivals in the pickup hour and four preceding hours; tabulates early gate arrivals by scheduled hour | How much of the pickup decline before the scheduled hour remains after accounting for actual arrivals? |
| 5.2 | `06_receipts.R`, E | one drop-off per driver every twelve hours | do overlapping windows of the same driver drive the result? |
| 5.4 | `08_long_delays.R` | outcome: 0/100 for no pickup within twelve hours, delay in bins | how much of the longer time to the next pickup is drivers who start no further trip? |
| 5.4 | `hours_2_to_12.R` | On the same drop-offs as Table 6, compare cumulative receipts at two and twelve hours across delay bins | After an hour of severe delays, how much did receipts change between hours two and twelve relative to the under-five-minute group? |
| 6.1 | `09_disruptions.R` | delay and cancelled share of the hours from 6 before to 3 after added | do drivers who drop off later gain what earlier ones lose? |
| 7 | `weather_peak_contrasts.R` | Joint contrasts from the Table 9 regressions at two and twelve hours | How do the estimated gaps vary with weather, commuting period and next pickup location? |
| 7 | `weather_peak_later.R` | Fit the Table 9 pickup-group specification to receipts from trips starting after hour two and by hour twelve | How much of the off-peak gap in adverse weather emerged after the first two hours? |
| 8 | `12_measurement.R`, R | receipts = fare + tip + surcharge | does leaving out the night and peak-hour surcharges (rule F1) matter? |
| 8 | `12_measurement.R`, U | a next record that fails a quality screen is classed by its recorded pickup place instead of "unlocated" | does rule D3 move the next-pickup estimates? |
| 8 | `12_measurement.R`, V | driver identifiers with more than 12,000 trips in the year left out | do identifiers that may be shared matter? |

`measurement_support_2011.csv` holds the counts and means behind the three checks of Section 8.

### The instrument (`S3_far_weather.R`, 2011)

    first stage    M_ah = p Z_ah + X'g + fixed effects + u
    second stage   Y_e  = b M-hat_ah + X'l + fixed effects + e

M: flights scheduled into the hour that are not at the airport when it ends. Z: flights from origins at
least 500 miles (805 km) away with bad weather at the origin in the three hours before departure (rules W1-W4).
X adds the number of far flights and of far flights with unknown weather, so that Z compares hours with
the same far traffic. Each airport is estimated on its own, without the calendar-hour effect (with one
airport it would absorb every hour). Receipt and pickup outcomes are estimated on the same cohort and share
one first stage for each airport. The unit is one more missing flight, not ten minutes of delay.

### The second year and the pre-analysis note (`S2_second_year.R`)

2012 is estimated by the same scripts with 2012 as their year; drop-offs dated 27 October to 11 November 2012
(Hurricane Sandy) are left out in build step 9. The two years are estimated separately and treated as
independent: z = (b_2011 - b_2012) / sqrt(se_2011^2 + se_2012^2).

The six outcomes of `PREANALYSIS_2026_11_09.md` are scored on two samples and written to
`prespecified_2012.csv`: `common`, every outcome on the complete-receipts cohort, as in the paper; and
`outcome-specific`, the three next-pickup outcomes on all eligible drop-offs, as they were scored before the
common cohort was adopted. Two of the six criteria are met on either sample (outside pickups, remaining shift).
The data rules of both years were revised after the 2012 estimates under the first set of rules had been seen;
the results under those first rules are not part of these files (see "Differences from the earlier code" in
DATA_CLEANING.md).

## 6. Checks built into the scripts

Every script stops if one of these fails.

- Parts add up to the whole, slope by slope: same + outside = any; Manhattan + other airport + elsewhere
  = outside; receipts 0-2 + 2-12 = 0-12; same-airport + outside receipts = two-hour receipts; hourly receipts
  cumulate to the cumulative ones; the six groups of Table 8 = the airport total, and their shares sum to one.
- The time to the next pickup is 720 minutes exactly when there is no pickup within twelve hours.
- The allocation's joint standard error reproduces the fixest standard error of a single class.
- Every drop-off regression stops if the variance of a reported combination is not positive.

## 7. Three rules that shape Tables 2 and 8 (confirmed by the author on 27 November 2026)

- **R1** hours around without flights: zero with an indicator (the earlier code: zero alone).
- **H2** receipts of an airport-hour: the receipts of the pickups with known receipts (0.5% unknown).
- **H4** class `unlocated`, separate from `start`.

## 8. Cautions when reading the results

- `dropoff_timing_2011.csv`: the covariance matrix clustered by driver and date is not positive definite in
  this regression (one indicator of an hour without flights is almost never one). fixest then replaces
  the non-positive eigenvalues, and with a matrix this badly scaled the replacement changed the standard
  errors of the delay terms by up to 84 percent and made them differ between numerically equivalent
  panels. `estimate_event()` in `functions.R` therefore takes the matrix as computed (`vcov_fix = FALSE`) and
  stops if the variance of any reported combination is not positive. Point estimates are not affected.
- The instrument is strong at JFK and weaker at LaGuardia; see the first-stage F in the results file.
- Everything in dollars is recorded receipts (fare + tip), not income net of costs.
- Tables 5 and 9 (panel B) condition on where the next pickup is, which is observed after the delay.
