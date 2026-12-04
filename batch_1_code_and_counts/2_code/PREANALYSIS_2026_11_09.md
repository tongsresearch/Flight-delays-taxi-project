# Pre-analysis note for the 2012 confirmation sample

Written 2026-11-09, before any 2012 outcome, exposure or regression has been computed. At the time of writing only the header and three sample rows of one 2012 monthly file have been viewed. The 2011 analysis was exploratory; this note fixes what will be run on 2012 so that 2012 can serve as a confirmation sample.

## 1. Sample and variables

The 2012 trip panel is built with the 2011 raw-to-panel code (`nyc_2012/R`), changed only in year constants (file names, daylight-saving dates 2012-03-11 and 2012-11-04, year window). The 2012 event builder must first reproduce the 2011 event master (`paper_main_2026_11_05/data/events.rds`: cohort sizes, exposure, outcomes, and the pooled coefficients for `any_60`, `income_2`, `income_12` to the printed digits) before it is applied to 2012. If exact reproduction is not achieved, the discrepancy is reported and the same builder is used for both years in all comparisons.

Events, cohorts, outcomes, exposure (`delay10`, `cancel10`), controls and fixed effects are those of the audited 2011 baseline specification (M1): airport-specific slopes; driver-by-airport, date-by-airport, weekday-hour-by-airport, origin-by-airport and shared calendar-hour effects; two-way clustering by driver and date; pooled slope weighted by airport event shares. Shifts use the six-hour-gap rule of `labour_supply_2026_11_09/code/01_build_outcomes.R`.

## 2. Exclusions fixed in advance

Hurricane Sandy: all events with drop-off dates from 2012-10-27 through 2012-11-11 are excluded from every 2012 regression (airport closures, transit shutdown, fuel shortage). A version without this exclusion is reported in the appendix only.

## 3. Primary confirmation family (six outcomes, delay coefficient, pooled)

| # | Outcome | 2011 estimate per 10 min | Confirmation criterion |
|---|---|---|---|
| C1 | Same-airport next pickup within 60 min (pp) | −1.047 | negative, 95% CI excludes 0 |
| C2 | Outside next pickup within 60 min (pp) | +0.492 | positive, 95% CI excludes 0 |
| C3 | Any next pickup within 60 min (pp) | −0.555 | negative, 95% CI excludes 0 |
| C4 | Receipts 0–2 h (USD) | −0.286 | negative, 95% CI excludes 0 |
| C5 | Receipts 2–12 h (USD) | −0.003 | 95% CI inside ±0.15 (no catch-up larger than half of C4's 2011 value) |
| C6 | Remaining shift minutes, capped at 720 | −0.15 | 95% CI upper bound below +0.5 (no extension of half the ~1.1 min lost) |

Holm adjustment across C1–C4. C5 and C6 are equivalence-type statements judged by their intervals. The offset ratio at 60, 120 and 720 minutes and the half-deficit horizon are reported descriptively beside their 2011 values (47/71/88 percent; about 100 minutes).

"Confirmed" means all of C1–C6 meet their criteria. Partial confirmation is reported as such, outcome by outcome. In addition, for C1–C4 we report whether the 2011 point estimate lies inside the 2012 interval; 2012 dollar magnitudes after the fare rise are not expected to equal 2011 values.

## 4. Secondary labour-supply and price family (reported in full, Holm within family)

Pickups 2–12 h; occupied minutes 2–12 h; shift ends within 2/4/6/8 h; event is last trip of shift; pickups per working hour 2–12 h; vacant minutes per pickup 2–12 h; tip rate on card trips 0–2 h and 0–12 h. The 2011 results are: no extension, no speed-up, tip rate flat, last-trip probability +0.10 pp.

## 5. Policy tests inside 2012 (secondary; power stated honestly)

**Fare rise, 2012-09-04 (+17 percent; JFK flat fare $45 to $52).** Specification: M1 with the delay and cancellation slopes interacted with a post-rise indicator; Sandy window excluded. Prediction if the loss is pure lost time at unchanged trip values: the trip-count gap is unchanged and the receipts gap is about 17 percent larger after the rise. The 2011 full-year interval for the two-hour receipts gap is about ±$0.10, while 17 percent of $0.286 is $0.05. This test therefore has little power for the dollar prediction and is reported as a consistency check, not as a gate. The trip-count and matching interactions (prediction: no change) are the informative part.

**Short Return change, notice dated 2012-10-19 (window 90 to 120 minutes at both airports; LGA area widened, JFK unchanged).** Prediction: waiting at LGA becomes relatively more attractive, so the LGA delay slope for outside pickups within 60 minutes becomes less positive relative to JFK. Because the change is followed ten days later by Sandy and the exact operational start date at the airports is not verified, this test is exploratory.

## 6. Pooled estimates

After the 2012 results are recorded, 2011 and 2012 are pooled (year-specific fixed effects and controls) for precision in the labour-supply family and in the far-origin weather estimates. Pooled results are labelled as such and do not replace the year-specific confirmation table.

## 7. What will not be done

No changes to the specification, the exclusion window, the shift rule, the outcome list or the criteria after 2012 outcomes are seen. Any additional analysis prompted by the 2012 results is labelled exploratory.

## Amendments made before any 2012 outcome was computed (2026-11-09)

1. Trip and fare files are paired by key and file position because the four-field key is not unique in 2012 (see `PIPELINE_NOTES.md`).
2. The fare-validity screen uses a date-specific tariff from 2012-09-04 and accepts either tariff after that date (see `PIPELINE_NOTES.md`).
3. Because meters were recalibrated gradually, September 2012 is excluded from the fare-rise interaction test; "pre" is January–August and "post" is October–December outside the Sandy window.
