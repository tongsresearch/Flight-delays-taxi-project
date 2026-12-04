# Data cleaning manual

This manual lists every rule that is applied to the taxi trip records between the files released by the
New York City Taxi and Limousine Commission (TLC) and the tables the regressions read. Each rule has a
number, a statement, the reason for it, the number of records it covers in 2011 and in 2012, and the
script that applies it.

The manual is written step by step, as the code is written. It covers Part A, the driver trip table
(steps 1 to 6); Part B, the flight-hour table (step 7); Part C, the airport drop-off events (step 8);
Part D, the event panel with its sample rules (step 9); Part E, what the driver did later (step 10);
Part F, the airport hour by hour and the order ledger (step 11); Part G, bad weather at far origins
(step 12); Part H, flights in the hours around; and Part I, the part of the city of the next pickup
(step 13).

## Principles

1. **No record is deleted.** Every one of the 176,897,199 trip records of 2011 and the 178,544,324 of
   2012 is in the trip table. A rule *marks* a record; it does not remove it. The reason is the question
   the paper asks: after a drop-off at an airport, which trip does the driver take next? If an unusable
   record were deleted, the trip after it would be mistaken for the next trip.
2. **No value is invented.** A value the source did not record is stored as missing. It is never
   replaced by a zero, an average or a guess. A record with a missing value can be left out of a
   regression; it cannot be given a made-up value.
3. **A rule that cannot be evaluated does not apply.** If a rule needs a value that is missing (for
   example, speed needs a distance), the record does not fail that rule. Missing values are covered by
   their own rules (A3.1 to A3.4, A5.7).
4. **Every record can be traced back.** `trip_id` is the year, the month of the source file and the
   row in that file, for example `2011-05-00119051`.
5. **Every step checks itself.** Each script ends with checks that stop the run if they fail: the number
   of rows is unchanged, and the counts agree with those of the earlier steps.

## The marks at a glance

| Mark | Meaning | Built from rules |
|---|---|---|
| `time_ok` | pickup and drop-off are unique moments, and the drop-off is later | A3.1, A3.2 |
| `place_ok` | pickup and drop-off coordinates were recorded | A3.3 |
| `amounts_ok` | paid in cash or by card | A3.5 |
| `sequence_ok` | the driver's order of trips is believable | A4.2, A4.3, A4.4 |
| `trip_ok` | the record is a usable trip | `time_ok`, `place_ok`, A4.1, `sequence_ok`, A5.1 to A5.7 |
| `receipts_ok` | the fare and tip can be used as receipts | `amounts_ok`, A6.1, A6.2 |

`trip_ok` and `receipts_ok` are separate on purpose. A trip whose amounts are unusable still shows where
the driver went and when.

| | 2011 | 2012 |
|---|---|---|
| All records | 176,897,199 | 178,544,324 |
| `trip_ok` | 170,209,957 (96.2%) | 169,945,934 (95.2%) |
| `trip_ok` and `receipts_ok` | 169,811,411 (96.0%) | 169,362,383 (94.9%) |
| Drop-offs at JFK or LaGuardia | 3,412,487 | 3,448,394 |
| of which `trip_ok` | 3,218,944 (94.3%) | 3,260,689 (94.6%) |
| of which `trip_ok` and `receipts_ok` | 3,216,093 | 3,248,193 |

Counts in this manual are numbers of records. One record can fail several rules, so the counts of
separate rules do not add up to the totals.

---

## Part A. The driver trip table

### Step 1. Import — `build/01_import.R`

The TLC released two text files for each month: a trip file (times, places, distance) and a fare file
(amounts, payment type).

**A1.1 Pairing by row.** Row *r* of the trip file and row *r* of the fare file are the same trip.
*Reason:* the two files are in the same order in all 24 months. The script requires that the two files
of a month have the same number of rows and that the vehicle, driver, vendor and pickup time agree on
every row; it stops otherwise. Pairing by those four fields alone would not work, because they are not
unique in January to May 2012 (for example, 1,844 groups of repeated values in January 2012).
*Records affected:* none; all 24 months pass.

**A1.2 Values are stored as written.** A number is stored as the source wrote it. A blank field is
stored as missing. Nothing is filled in.

**A1.3 Driver and vehicle identifiers are year-specific.** The TLC assigned new identifiers each year,
so the year is put in front of each (`2011:...`). A driver cannot be followed from one year to the next.

**A1.4 Times.** The source gives New York wall-clock times without a time zone. Each is converted to
a moment in universal time (UTC). The conversion has no unique answer in two hours of the year:

| | 2011 | 2012 | Records with a time in that hour (2011 / 2012) |
|---|---|---|---|
| Clocks go forward: 02:00 to 03:00 does not exist | 13 March | 11 March | 0 / 0 |
| Clocks go back: 01:00 to 02:00 happens twice | 6 November | 4 November | 54,752 / 43,408 |

For a time in the repeated hour, the wall-clock time is kept and the UTC time is left missing.
*Reason:* the record does not say whether it belongs to the first or the second pass through that hour.
The file order, the vendor's duration field and the meter were examined and do not settle it for most
records, so the hour is not guessed. The conversion rule is checked against the time-zone database at
every half hour of the year.

**Checks of step 1:** rows read equal the lines of the text file; the first, middle and last record of
every file are found again in the text at the stated row.

### Step 2. Order — `build/02_driver_trips.R`

**A2.1 Order of a driver's trips.** Within a driver and year, trips are ordered by wall-clock pickup
time; trips with the same pickup time are ordered by source month and row. `trip_number` is 1, 2, 3, ...
in that order. *Reason:* the tie-break makes the order the same in every run.

**A2.2 Trips with the same pickup time are kept and marked** (`same_pickup_time`). *Reason:* two trips
of one driver that start in the same second cannot both be right, but the data do not say which is wrong.
*Records:* 3,654 in 2011; 20,038 in 2012 (the repeated records of January to May 2012, see A1.1).

Drivers: 39,457 in 2011; 40,383 in 2012.

### Step 3. Was the value recorded? — `build/03_mark_trips.R`

This step asks only whether a value was recorded, not whether it is plausible.

| Rule | Statement | Mark | 2011 | 2012 |
|---|---|---|---|---|
| A3.1 | A pickup or drop-off time in the repeated hour (A1.4) is not usable | `time_ok` = no | 54,752 | 43,408 |
| A3.2 | A drop-off that is not later than the pickup is not usable | `time_ok` = no | 424,830 | 412,089 |
| A3.3 | A coordinate of zero means the position was not recorded; both coordinates of that end are stored as missing | `place_ok` = no | pickup 4,003,649; drop-off 3,899,901; either 4,084,210 | pickup 4,078,670; drop-off 4,170,269; either 4,317,333 |
| A3.4 | A distance, meter duration or passenger count of zero is stored as missing | none at this step (distance: see A5.7) | 1,738,001; 331,528; 2,547,937 | 3,772,588; 409,510; 1,274,858 |
| A3.5 | A payment type other than cash or card (no charge, dispute, unknown) is not a normal payment | `amounts_ok` = no | 0 | 482,607 |

*Reason for A3.3 and A3.4:* the source wrote 0 where it had no value. Example, January 2011 trip file,
line 45: a trip of 598 seconds and 2.7 miles whose four coordinates are `0,0,0,0`. A trip in New York
is not at longitude 0, latitude 0. Under principle 2 these zeros are stored as missing, not kept as the
number zero.

*Note on tips:* the tip of a cash trip is recorded as 0 in nearly all records, because cash tips do not
pass through the meter. This is not changed here. How tips enter receipts is defined with the event
panel (Part C).

**A3.6 The next trip.** `next_trip_id` is the `trip_id` of the driver's next trip in the order of A2.1,
whatever its marks. It is missing only on the driver's last trip of the year (39,457; 40,383).

### Step 4. Order believable, place, time to the next trip — `build/04_link_trips.R`

**A4.1 Place.** Each end of a trip is given one place from its coordinates: `JFK` (taxi zone 132),
`LGA` (LaGuardia, taxi zone 138), `MAN` (the 69 taxi zones of Manhattan) or `OTHER`. The place is
missing if the coordinates are missing (A3.3) or lie outside the box from 75°W to 71°W and 39°N to 42°N.
*Reason for the box:* coordinates far from New York are recording errors and cannot be located.
*Records with a coordinate outside the box:* 218,814 in 2011; 211,109 in 2012.

Drop-offs by place:

| | 2011 | 2012 |
|---|---|---|
| Manhattan | 153,745,423 | 154,865,187 |
| Other | 15,708,932 | 15,953,811 |
| LaGuardia | 2,138,800 | 2,159,932 |
| JFK | 1,273,687 | 1,288,462 |
| Missing | 4,030,357 | 4,276,932 |

**A4.2 Same pickup time** — the mark of A2.2.

**A4.3 Overlap with the driver's own trips** (`overlaps_own_trip`). A trip overlaps if it starts before
an earlier trip of the same driver has ended, or ends after the driver's next trip has started.
*Reason:* a driver cannot carry out two trips at once; at least one record is wrong and the data do not
say which, so every trip involved is marked. *Records:* 316,326 in 2011; 173,353 in 2012.
*Note:* one record with a drop-off time that is hours too late marks all the driver's trips in those
hours.

**A4.4 Two drivers in one vehicle** (`vehicle_conflict`). A trip is marked if it overlaps in time with
a trip of a different driver in the same vehicle. Trips longer than three hours are not compared (they
fail A5.2). *Reason:* a taxi has one driver at a time. *Records:* 18,830 in 2011; 8,193 in 2012.

**`sequence_ok`** = none of A4.2, A4.3, A4.4. *Not ok:* 333,046 in 2011 (0.19%); 191,515 in 2012 (0.11%).

**A4.5 Time to the next trip.** `minutes_to_next` is the next trip's pickup minus this trip's drop-off,
in minutes, in UTC. It is missing if either time is missing. `next_pickup_place` is the pickup place of
the next trip. Whether a gap counts (for example, "within 60 minutes") is decided in Part C. All 153,354
negative gaps of 2011 are in records that are not `sequence_ok`.

### Step 5. Is the trip physically believable? — `build/05_screen_trips.R`

Duration is drop-off minus pickup in UTC, for trips that are `time_ok`.

| Rule | Mark | Fails if | Reason | 2011 | 2012 |
|---|---|---|---|---|---|
| A5.1 | `too_short` | under 10 seconds, or under 1 minute with a fare above $10 | not a completed trip | 237,307 | 289,518 |
| A5.2 | `too_long` | over 3 hours | longer than any trip inside the region; usually a meter left running | 2,868 | 4,815 |
| A5.3 | `too_fast` | distance / duration is above 80 miles per hour | distance or times are wrong | 86,762 | 115,700 |
| A5.4 | `meter_mismatch` | the meter's own duration differs from the duration by more than 1 minute | the times are not the times of this trip | 225,901 | 63,077 |
| A5.5 | `route_implausible` | a trip between JFK and Manhattan under 5 minutes or under 10 miles; or a trip between an airport and Manhattan whose distance + 0.5 mile is below 0.8 × the straight-line distance | coordinates and distance contradict each other, so the trip may not be an airport trip at all | 134,231 | 159,741 |
| A5.6 | `too_far` | distance above 100 miles | outside the region | 0 | 0 |
| A5.7 | `no_distance` | the distance was not recorded (A3.4) | A5.3 and A5.5 cannot be checked | 1,738,001 | 3,772,588 |

*Note on A5.4:* this rule can only fail for the vendor CMT. The duration field of the vendor VTS is
computed from the two timestamps and always agrees with them.

*Note on A5.6:* no record fails, because the TLC removed extreme values before release.

**`trip_ok`** = `time_ok`, `place_ok`, both places known (A4.1), `sequence_ok`, and none of A5.1 to A5.7.

### Step 6. Can the amounts be used as receipts? — `build/06_screen_amounts.R`

**A6.1 Amounts add up** (`amounts_inconsistent`). The record fails if the fare is not positive, if the
tip, surcharge, tax or tolls is negative, or if fare + tip + surcharge + tax + tolls differs from the
total by more than 5 cents. *Records:* 135 in 2011; 10 in 2012.

**A6.2 Fare possible under the tariff** (`fare_off_tariff`). *Records:* 491,866 in 2011; 357,385 in 2012.

| Rate code | Fails if |
|---|---|
| 1 Standard | fare below $2.10, or above $2.50 + rate per mile × miles + rate per minute × minutes + $2 |
| 2 JFK flat fare | fare more than $1 away from $45 (from the fare rise: from both $45 and $52) |
| 3 Newark | fare below $17.10, or above the Newark base + rate per mile × miles + rate per minute × minutes + $2 |
| 4 Out of town | fare below $2.10, or above $2.50 + 2 × rate per mile × miles + 2 × rate per minute × minutes + $2 |
| Other (negotiated fare, group ride, ...) | no rule |

| | Until 3 September 2012 | From 4 September 2012 |
|---|---|---|
| Rate per mile | $2.00 | $2.50 |
| Rate per minute | $0.40 | $0.50 |
| JFK flat fare | $45 | $52 |
| Newark base | $17.50 | $20.00 |

*Reason:* the upper bound charges every mile and every minute, which no meter does, and adds $2. A fare
above it cannot come from the recorded distance and duration. *Example:* 2011, standard rate, 1.22 miles,
25 minutes, fare $27.70; the bound is 2.50 + 2.44 + 10.00 + 2.00 = $16.94.
*Reason for accepting both flat fares after the rise:* meters were recalibrated over several weeks.

**`receipts_ok`** = `amounts_ok` (A3.5) and neither A6.1 nor A6.2.

---

## Part B. The flight-hour table — `build/07_flights.R`

**Source.** Bureau of Transportation Statistics (BTS), On-Time Performance: one row per flight with
destination JFK or LaGuardia. **The source covers US domestic flights only.** International arrivals,
which are a large part of JFK's traffic, are not in it. "Delay" in this project is the delay of domestic
arrivals.

| | 2011 | 2012 |
|---|---|---|
| Flights scheduled to arrive at JFK | 94,401 | 97,096 |
| Flights scheduled to arrive at LaGuardia | 97,940 | 99,373 |
| Cancelled (JFK / LaGuardia) | 2,594 / 4,658 | 1,614 / 3,361 |
| Diverted (JFK / LaGuardia) | 400 / 434 | 305 / 398 |

Running example: a flight scheduled to arrive at JFK at 10:50 that arrives at 11:20.

| Rule | Statement | In the example |
|---|---|---|
| B1 | The scheduled arrival moment is the scheduled departure, on the clock of the origin airport, plus the scheduled flight time, converted to UTC | 10:50 New York time |
| B2 | A flight belongs to the clock hour of its *scheduled* arrival | JFK, hour 10 |
| B3 | The delay of a flight is the minutes by which it arrives after schedule; an early arrival is a delay of zero, not a negative delay | 30 minutes |
| B4 | The delay of an hour is the mean delay of the flights of that hour that arrived (`delay10`, in units of 10 minutes) | 3.0 if it is the only flight |
| B5 | The cancellation rate of an hour is (cancelled + diverted flights) / scheduled flights (`cancel10`, in units of 10 percentage points) | 0 |
| B6 | A diverted flight counts as a cancelled flight: it does not reach the airport as scheduled. It is not part of the mean delay | — |
| B7 | `landings` counts flights by the clock hour of their *actual* arrival | JFK, hour 11 |
| B8 | In an hour with no scheduled flight, `delay10` and `cancel10` are missing, not zero | — |
| B9 | In an hour whose scheduled flights were all cancelled or diverted, `delay10` is missing and `cancel10` is 10 (100 percent) | — |

*Reason for B1 and its check:* the source gives clock times without dates for arrivals, and origins are
in other time zones. The computed moment, shown on a New York clock, must equal the published scheduled
arrival time; a flight for which it does not would be left out. *Flights left out:* 0 in both years.
The actual arrival moment (scheduled moment + arrival delay) is checked against the published actual
arrival time in the same way; all flights pass.

*Reason for B3:* about six flights in ten arrive early. If early arrivals were negative delays, one
flight 20 minutes early and one 20 minutes late would average to zero, although the late flight kept
its passengers, and the drivers waiting for them, 20 minutes longer.

*Reason for B6 (decided on 26 November 2026):* for a driver waiting at the airport, a flight that is
diverted is like a flight that is cancelled: its passengers do not come out as scheduled. The source
file does not say whether a diverted flight reached the airport later. The numbers of cancelled and of
diverted flights are kept in separate columns (`cancelled_n`, `diverted_n`).

*Reason for B8 and B9:* principle 2. A delay is measured on flights that arrive. A flight delayed by
three hours arrives and enters the mean with 180 minutes; there is no upper limit. A cancelled or
diverted flight never arrives, so it has no delay in minutes; it enters `cancel10` instead. An hour with
no scheduled flight (mostly 01:00 to 05:00) has neither. Airport drop-offs in these hours have no delay
value and cannot enter a regression on delay: among `trip_ok` drop-offs, 26,664 at JFK (2.4%) and 240,085
at LaGuardia (11.5%) in 2011; 23,796 (2.1%) and 304,068 (14.4%) in 2012 fall in hours with no scheduled
flight, and 623 / 1,334 (2011) and 823 / 1,235 (2012) in hours where none arrived.

| Hours of the year (JFK / LaGuardia) | 2011 | 2012 |
|---|---|---|
| All clock hours | 8,760 / 8,760 | 8,784 / 8,784 |
| B8: no flight scheduled | 1,380 / 2,158 | 1,357 / 2,359 |
| B9: flights scheduled, none arrived | 55 / 48 | 52 / 59 |
| Mean delay of an hour with arrivals, minutes | 15.6 / 15.7 | 12.0 / 13.3 |
| Mean cancellation rate of an hour with flights, percent (cancelled or diverted) | 3.08 / 4.92 | 2.00 / 3.55 |

The table has one row for every clock hour of the year and airport, including hours without flights
(counts are then zero, which is a true zero). The December before the year is read as well, because a
flight scheduled on 31 December can land on 1 January.

*Comparison with the earlier code:* `scheduled_n`, `cancelled_n`, `delay10` and `landings` are identical
in every hour of both years. `cancel10` differs in the hours with a diverted flight, because of B6
(492 hours in 2011, 420 in 2012); the earlier code did not count diverted flights as cancelled.

The file of single flights (`5_built_data/<year>/flights.rds`) also keeps each flight's origin and scheduled
departure; Part G reads them, and `analysis/01_setting.R` reads the file for the flight statistics of Section 2.

---

## Part C. Airport drop-off events — `build/08_events.R`

An event is one drop-off at JFK or LaGuardia. The table has one row per event, with what the driver did
in the twelve hours after it. Running example: event `2011-05-00119051`, a drop-off at JFK at 05:27 on
1 May 2011; the driver's next trip starts at JFK at 07:27 (119.8 minutes later), fare $45, paid in cash.

### C. Which drop-offs are events

| Rule | Statement | Reason | 2011 | 2012 |
|---|---|---|---|---|
| C1 | The drop-off place is JFK or LaGuardia (A4.1) | the object of the study | 3,412,487 | 3,448,394 |
| C2 | The trip is `trip_ok` | otherwise it is not certain that it is an airport drop-off, or when it happened | 3,218,944 left | 3,260,689 left |
| C3 | The twelve hours after the drop-off are inside the year | driver identifiers change each year (A1.3), so a driver cannot be followed into January | −1,541 | −1,785 |
| C4 | The twelve hours after the drop-off do not contain the hour repeated when the clocks go back (A1.4) | records in that hour have no known moment, so what the driver did in it is not known | −2,393 | −1,742 |
| | **Events** | | **3,215,010** | **3,257,162** |
| | JFK / LaGuardia | | 1,130,386 / 2,084,624 | 1,142,673 / 2,114,489 |

*Note on C4 (decided on 26 November 2026):* the rule leaves out drop-offs in the 14 hours whose
follow-up period contains the two real hours of the repeated clock hour. The day the clocks go forward
in March needs no rule: no record falls in the hour that does not exist, and of the 5,240 trips of 2011
that cross that moment only 8 fail the meter check (A5.4), so the time conversion is right on that day.
The earlier code left out every drop-off whose follow-up period touched either clock-change *day*
(25,747 in 2011; 21,201 in 2012). With that rule the number of events is 3,191,656 and 3,237,703,
exactly the numbers of the earlier code.

The 2012 events still include the days of Hurricane Sandy; those are left out in Part D.

### D. The next pickup

| Rule | Statement | In the example |
|---|---|---|
| D1 | The next trip is the next record in the driver's order (A3.6), whatever its marks. It is never skipped | trip 2428 |
| D2 | The gap is the next pickup minus this drop-off (A4.5) | 119.8 minutes |
| D3 | Within 60 minutes, each event is in exactly one of six classes (table below) | `none` |
| D4 | A next pickup at the *other* airport less than 5 minutes after the drop-off is `unlocated` | — |
| D5 | The same classes are built for 120 minutes and for 720 minutes | 120: `same`; 720: `same` |
| D6 | `wait_minutes` is the gap to the next pickup; 720 if there is no pickup within twelve hours; missing if the next record is `unlocated` | 119.8 |

| Class (D3) | Condition | 2011 JFK | 2011 LGA | 2012 JFK | 2012 LGA |
|---|---|---|---|---|---|
| `same` | a next record within 60 minutes, `trip_ok`, picked up at the same airport | 25.36% | 41.77% | 26.21% | 42.21% |
| `manhattan` | ..., picked up in Manhattan | 8.49% | 18.98% | 8.14% | 18.45% |
| `other_airport` | ..., picked up at the other airport | 5.95% | 0.93% | 5.73% | 1.17% |
| `elsewhere` | ..., picked up anywhere else | 5.79% | 9.25% | 5.68% | 8.98% |
| `none` | no next record, or the next record is more than 60 minutes later | 52.97% | 28.24% | 52.15% | 27.74% |
| `unlocated` | a next record within 60 minutes that is not `trip_ok`, or whose gap is not known | 1.44% | 0.84% | 2.10% | 1.46% |

*Reason for D1:* skipping an unusable record would present a later trip as the next one and overstate
the wait.

*Reason for the class `unlocated` (decided on 26 November 2026):* the driver did take a trip within the
hour; only its place is unknown. The earlier code counted these events as "no pickup within 60 minutes",
which is not what happened. With a separate class nothing is assumed and the six classes add up to 100.
The four located classes are unchanged; `none` is 0.8 to 2.1 points lower than in the earlier code.

*Reason for D4:* the airports are more than ten minutes apart by road, so one of the two records has a
wrong position. *Events:* 26 in 2011; 71 in 2012.

*Reason for D6:* if there is no pickup within twelve hours the wait is known to be at least 720 minutes,
so 720 is a true lower bound (453,390 events in 2011; 460,731 in 2012). If the next record is
`unlocated`, the wait is not known and is left missing (64,201; 93,930). The earlier code wrote 720 in
both cases.

### F. Receipts

| Rule | Statement | In the example |
|---|---|---|
| F1 | The receipts of a trip are fare + tip. Surcharge, tax and tolls are not the driver's | $45 |
| F2 | Receipts within *h* hours are the receipts of the trips that *start* within *h* hours of the drop-off, counted in full even if they end later | the trip of 07:27:07 starts inside the two hours that end at 07:27:17 |
| F3 | One cumulative amount for each *h* from 1 to 12 (`receipts_1` ... `receipts_12`) | 0, 45, 45, ..., 45 |
| F4 | If no trip starts in the period, receipts are $0. This is a true zero | `receipts_1` = 0 |
| F5 | If a trip that starts in the period cannot be counted, receipts for that period are missing; a partial sum is not used | — |
| F6 | `pickups_2` (number of trips) and `occupied_2` (minutes with a passenger) in the first two hours follow the same rule | 1 trip |

*Limitation of F1:* the tip of a cash trip is not recorded, so the receipts of cash trips are the fare
alone. About half of twelve-hour receipts come from cash trips.

**Which trips can be counted (F5, decided on 26 November 2026).** A trip can be counted if it is
`receipts_ok` and `trip_ok`, except that a missing distance (A5.7) alone does not prevent counting.
*Reason:* to know what a trip earned one needs to know that it is a real trip (order believable), when
it started, and its amounts. The distance is not needed. *Cost:* the fare of a trip without a distance
cannot be checked against the tariff (A6.2). A drop-off must still pass all rules, including A5.7, to
be an event (C2).

| Events with complete receipts | 2011 | 2012 |
|---|---|---|
| Two hours | 3,137,813 (97.6%) | 3,136,969 (96.3%) |
| Twelve hours, this rule | 2,983,354 (92.8%) | 2,919,424 (89.6%) |
| Twelve hours, if a missing distance prevented counting (earlier code) | 2,916,974 (90.7%) | 2,569,489 (78.9%) |

Of the 2012 events, 15.7% have a trip without a recorded distance in their twelve hours. Losing them
would not be a random loss: it depends on the meter of the vehicle.

| Means over events with complete receipts | 2011 JFK | 2011 LGA | 2012 JFK | 2012 LGA |
|---|---|---|---|---|
| Receipts, two hours | $36.80 | $42.90 | $39.27 | $46.32 |
| Receipts, twelve hours | $130.24 | $140.37 | $134.11 | $145.99 |
| No trip in two hours | 25.7% | 17.0% | 26.3% | 16.9% |

The shifts, and with them the remaining shift quoted in Section 5.2 of the paper, are built in Part E.

---

## Part D. The event panel — `build/09_event_panel.R`

The event panel is the table the event regressions read: one row per event in the sample, with the
flight measures of its airport and hour, the controls, and the outcomes.

### G. Variables attached to each event

| Rule | Statement |
|---|---|
| G1 | An event belongs to the airport and clock hour of its drop-off |
| G2 | From the flight-hour table (Part B): `delay10`, `cancel10`, `scheduled_n` of that airport and hour |
| G3 | Weather: the latest report of the airport's station at or before the start of the hour, if it is at most two hours old: wind speed (knots), visibility (miles), temperature (°F), precipitation in the last hour (inches) |
| G4 | Cells for fixed effects: `date` and `wh` (weekday × hour of day) on a New York clock, `origin` (pickup place of the trip into the airport), driver |
| G5 | Outcomes within 60 minutes are coded 0 or 100, so that a slope reads in percentage points: `next_same`, `next_manhattan`, `next_other_airport`, `next_elsewhere`, `next_none`, `next_unlocated`. The six add up to 100 for every event |

**Precipitation (G3, decided on 26 November 2026).** Wind, visibility and temperature are missing in at
most 3 hours of a year at each airport. Precipitation is different:

| Hours of the year at JFK | 2011 | 2012 |
|---|---|---|
| A positive amount reported | 1,276 | 1,150 |
| Zero reported | 90 | 7,245 |
| Not reported | 7,394 | 389 |

In 2011 the station left the field empty in most hours without rain; in 2012 it wrote zero. Requiring a
reported value would leave 406,441 events in 2011. The amount is therefore entered as zero where it was
not reported (`precip_observed`), together with an indicator that it was not reported
(`precip_missing`). The indicator keeps the regression from reading those hours as a measured zero.
Precipitation is a control; it is not the exposure and not an outcome. Apart from the hours around of rule R1 (Part H), which are treated the same way, this is the only
place where a value is entered for a missing one.

### S. The sample

| Rule | Statement | Reason | 2011 kept | 2012 kept |
|---|---|---|---|---|
| | All events (Part C) | | 3,215,010 | 3,257,162 |
| S1 | Flights were scheduled to arrive in the drop-off hour | otherwise there is no delay to speak of (B8) | 2,948,264 | 2,929,302 |
| S2 | At least one of them arrived | otherwise the delay is missing (B9) | 2,946,307 | 2,927,244 |
| S3 | Wind, visibility, temperature and the inbound trip are known | a regression needs every control | 2,946,307 | 2,926,741 |
| S4 | Both airports have an event in the clock hour | the model has an effect of the calendar hour common to both airports; an hour seen at one airport only does not identify it | 2,859,388 | 2,810,201 |
| S5 | Not in the Sandy days, 27 October to 11 November 2012 | airport closures, transit shutdown and fuel shortage; fixed in the pre-analysis note before any 2012 outcome was computed | 2,859,388 | 2,729,285 |

The events left after S5 are the **matching cohort**. The **earnings cohort** is the part of it with
complete twelve-hour receipts (F5).

| | 2011 | 2012 |
|---|---|---|
| Matching cohort | 2,859,388 | 2,729,285 |
| JFK / LaGuardia | 1,017,727 / 1,841,661 | 967,653 / 1,761,632 |
| Clock hours | 6,443 | 6,126 |
| Drivers | 36,561 | 37,284 |
| Receipts complete for two hours | 2,788,514 | 2,625,236 |
| Earnings cohort (twelve hours) | 2,652,834 (92.8%) | 2,448,407 (89.7%) |

*Example of S4:* event `2011-05-00119051` (JFK, 1 May 2011, 05:27) is not in the sample. JFK had 14
scheduled arrivals in that hour, but LaGuardia had none, so its events of that hour fail S1 and the hour
is seen at one airport only.

*Comparison with the earlier code, event by event:* every event of the earlier panel is in this panel
(2,837,885 and 2,716,838 events). On those events the delay, the scheduled flights, the weather, the
inbound trip, the cells, the four located next-pickup outcomes, the two-hour pickups and every receipts
value present in both are identical. The differences are the decided ones: `cancel10` (B6), `next_none`
(D3: `next_none` + `next_unlocated` here equals `next_none` there, in every event), which events have
receipts (F5, A3.5), and 21,503 (2011) and 12,447 (2012) more events (C4).

**Columns added for Tables 3 and 4 (27 November 2026).** `next_located`: the driver's next record of the
year, whenever it comes, is a usable trip with a known place (and is not the other airport within five
minutes, D4). `next_observed_same`: 0 or 100, that trip starts at the airport of the drop-off; missing if
not located. `receipts_2_same`, `receipts_2_outside`: two-hour receipts from trips picked up at the
airport of the drop-off and anywhere else; they add up to `receipts_2` in every event, because a trip
counted in receipts always has a known pickup place. `receipts_late` = `receipts_12` - `receipts_2`.

---

## Part E. What the driver did later — `build/10_labour.R`

One row per event of the earnings cohort (`5_built_data/panels/labour_<year>.rds`). The paper reports one of its variables,
the remaining shift (`analysis/06_receipts.R`, Section 5.2); the others were reported in an earlier, longer version.

**L1 Shift.** A shift is a run of a driver's records with less than six hours between a pickup and the
latest earlier drop-off. Shifts are built from every record whose times are usable (`time_ok`) and that
lasts at most six hours. *Reason:* a record with unusable amounts or place still shows that the driver
was working; a record with unusable times cannot be placed in the day.

**L2 Cohort.** The outcomes are defined for the earnings cohort only: 2,652,834 events in 2011 and
2,448,407 in 2012. *Reason:* in that cohort every record of the twelve hours can be counted (F5), so no
outcome rests on a record with unusable times or amounts.

**L3 Outcomes.** "Hours 2 to 12" is the time from two hours after the drop-off up to and including
twelve hours after it, the same convention as receipts (F2).

| Outcome | Definition | Missing when | 2011 mean | 2011 missing |
|---|---|---|---|---|
| `remaining_shift` | minutes from the drop-off to the last drop-off of its shift, at most 720 | never | 302.8 | 0 |
| `ends_4h`, `ends_8h` | 0 or 100: the shift ends within 4, within 8 hours | never | 41.8, 76.9 | 0 |
| `pickups_late` | trips that start in hours 2 to 12 | never | 8.16 | 0 |
| `work_minutes` | minutes of the driver's shifts that fall in hours 2 to 12 | never | 205.3 | 0 |
| `occupied_minutes` | of those, minutes with a passenger (only the part of a trip inside hours 2 to 12) | never | 109.6 | 0 |
| `vacant_minutes` | `work_minutes` - `occupied_minutes`: gaps between trips inside a shift; breaks between shifts are not counted | never | 95.7 | 0 |
| `pickups_per_hour` | `pickups_late` per hour of `work_minutes` | the driver did not work in hours 2 to 12 | 2.45 | 652,506 |
| `speed` | miles per hour with a passenger: total distance over total duration of the usable trips that start in hours 2 to 12 | no such trip | 14.4 | 722,652 |
| `tip_rate` | tips as a percentage of fares on the card trips that start within twelve hours | no card trip | 19.1 | 546,645 |

A zero here is a count of zero (no later pickup, no minute at work); a ratio without a denominator is
missing, never zero. A trip that starts exactly at the twelve-hour mark counts as a pickup and adds no
working time (about one event in 30,000).

---

## Part F. The airport hour by hour — `build/11_airport_hours.R`

**H1 Sample hours.** The airport-hours of the event panel: 12,886 in 2011 (6,443 clock hours at each
airport) and 12,252 in 2012.

**H2 Pickups and receipts of an hour.** `pickups`: usable trips (`trip_ok`) that start at the airport in
the hour. `receipts`: fare + tip of those whose receipts are known (`receipts_ok`). `receipts_unknown`
counts the others: 24,765 of 5,178,666 pickups in 2011 (0.5%), 35,933 of 5,376,402 in 2012 (0.7%).
*Reason:* making an hour's receipts missing whenever one of its several hundred pickups has no usable
amount would leave almost no hour. So the outcome is defined as the receipts of the pickups with known
receipts, and it is described that way wherever it is used. An hour without a pickup has a count of zero.
*Comparison:* in every hour of the earlier panel, `pickups` is identical.

**H3 Tips.** Card trips with known receipts that start at the airport in the hour: `card_trips`,
`tip_dollars` (mean tip per trip) and `tip_rate` (tips as a percentage of fares). Both are missing in an
hour without a card trip (one hour in 2011). Cash tips are not recorded by the meter.

**H4 Class of a pickup** (the ledger). Where the driver's previous record ended and how many clock hours
before the hour of the pickup:

| Class | Meaning | Share of pickups, 2011 |
|---|---|---|
| `j0` .. `j6` | at this airport, 0 .. 6 clock hours before | 30.0% |
| `e0` .. `e6` | at a known place elsewhere, 0 .. 6 clock hours before | 48.8% |
| `unlocated` | a previous record within six clock hours whose place is not known, or whose times are not usable | 0.8% |
| `start` | no previous record, or one that ended more than six clock hours before | 20.4% |

Every pickup is in exactly one class; the classes add up to the hour (checked). The earlier code put
`unlocated` into `start`.

**H5 Drivers present around hour t-k** (k = 2..5). A pickup in hour t is flagged for k if the same
driver was seen at this airport in clock hours t-k-2 to t-k+1: `dropped_*` if seen by a drop-off,
`seen_*` if by a drop-off or a pickup. Only records with usable times are used.

---

## Part G. Bad weather at far origins — `build/12_far_weather.R` (2011)

| Rule | Statement |
|---|---|
| W1 | A flight is *far* if the great-circle distance from its origin to the New York airport is at least 500 miles: 142,037 of 192,341 flights. |
| W2 | A weather report is *bad* if it shows any of: at least 0.10 inch of rain in the hour; visibility under 3 miles; wind or gust of at least 25 knots; thunderstorm, freezing precipitation, snow, snow grains, ice pellets, ice crystals or small hail. |
| W3 | A far flight is *exposed* if a bad report falls in the three hours before its scheduled departure (18,131 flights). If there is no report with visibility and wind in those three hours it is *unknown* (1,351 flights) and is counted separately, never as unexposed. |
| W4 | A flight is *missing* in its hour if it is not at the airport when the hour of its scheduled arrival ends: late past the hour, cancelled or diverted. |

*Edges of W3:* the three hours are [departure - 3 h, departure): a report in the very minute of departure
is not counted. A flight with a bad report is exposed even if no report in the window has both visibility
and wind; `unknown` is only for flights with no bad report and no complete report.

Counts per airport and hour: `flights_n`, `missing_n`, `far_n`, `exposed_n`, `unknown_n`; zero in an hour
without a flight (a count). The station reports are in `1_raw_data/asos/2011/`; five stations come from an
earlier download without gusts and weather codes (`FALLBACK_NOTE.txt`). Hour by hour, `flights_n`,
`far_n`, `exposed_n` and `unknown_n` equal the pilot of 1 November 2026; `missing_n` differs in 5% of
hours by flights arriving in the very minute the hour ends (here they are missing).

---

## Part H. Flights in the hours around — `analysis/functions.R`, `add_hours_around`

**R1** (decided on 27 November 2026). Equation (1) and one robustness
check use the delay and the cancelled share of hours before and after the row's hour. Some of those
hours have no scheduled flight (B8: 1,380 hours at JFK and 2,158 at LaGuardia in 2011, almost all at
night) or none that arrived (B9: 55 and 48). Their delay stays unknown. The variable is entered as zero
**together with an indicator** that it is not defined (`nodelay_*`, `noflight_*`), the same treatment as
unreported precipitation (G3), so the regression never reads such an hour as a measured zero delay.
*Why not leave the row out:* LaGuardia has no arrivals in several hours of every night, so every hour of
the day has such an hour within its window of sixteen; leaving rows out would leave no sample.
An hour outside the year is missing, and the row drops out (12 airport-hours at the start of the year).
The earlier code entered zero without an indicator.

---

## Part I. The part of the city of the next pickup — `build/13_next_pickup_regions.R`

The six classes of rule D3 are kept. Two of them are split by the coordinates of the next pickup; nothing
else changes, and the parts add up to the class, event by event (checked).

| Rule | Statement |
|---|---|
| Z1 | The zone of a pickup is the taxi zone (`1_raw_data/taxi_zones.geojson`: 263 polygons, 260 zones) that contains its coordinates; its borough is the borough of that zone. A point in no zone is *outside the city* (New Jersey, Westchester, Nassau, water): 3,465 of 1,920,462 distinct points in 2011. No point lies on the border of two zones. |
| Z2 | Manhattan is cut along its streets at 59th Street and at 110th Street, the two ends of Central Park. The streets run 29 degrees off east-west; the position of a point along the avenues is measured in metres from Columbus Circle. *Check in the code:* the Fifth Avenue end of each street lies within 30 metres of the same position as its Eighth Avenue end. |

| Region within 60 minutes | From class | 2011 JFK | 2011 LGA | 2012 JFK | 2012 LGA |
|---|---|---|---|---|---|
| `manhattan_south` (below 59th Street) | `manhattan` | 3.12% | 6.31% | 2.91% | 5.80% |
| `manhattan_middle` (59th to 110th) | `manhattan` | 3.43% | 9.17% | 2.89% | 7.98% |
| `manhattan_north` (above 110th) | `manhattan` | 0.25% | 0.63% | 0.24% | 0.63% |
| `queens` | `elsewhere` | 5.11% | 8.73% | 4.79% | 8.22% |
| `brooklyn` | `elsewhere` | 0.33% | 0.13% | 0.36% | 0.17% |
| `bronx`, `staten_island`, `outside_city` | `elsewhere` | 0.07% | 0.09% | 0.05% | 0.07% |

Shares are of the events of the sample (Part D). The regressions of the paper do not use `region_60`; they use the
borough of the next pickup within twelve hours (`borough_720`, rule Z1), which separates the next pickups in the
five boroughs from those outside the city (Tables 5 and 9). `next_pickup_zones_<year>.rds` counts the next
pickup within twelve hours by taxi zone for the map: 831,461 of 832,819 located next pickups after a
JFK drop-off and 1,596,882 of 1,598,989 after a LaGuardia drop-off lie in a zone (2011).

*Reason for Z2:* 59th Street separates Midtown from the residential Upper East and Upper West Side;
110th Street separates these from Harlem. The earlier drafts used three bands of Manhattan without a
written rule; this one is stated and checked.

---

## Differences from the earlier code (`code/`)

The rules above were written independently and compared, record by record, with the output of the
earlier code (`reviewer_run/`).

| Mark | 2011 | 2012 |
|---|---|---|
| `trip_ok` | 1 record differs | identical |
| `trip_ok` and `receipts_ok` | 1 record differs | 301,189 records differ |

1. **One trip on the night of 6 November 2011.** Pickup 00:35, drop-off 02:17, across the hour in which
   the clocks went back; the true duration is 2 h 42 min and the meter recorded 1 h 42 min. Here it fails
   A5.4. The earlier code had an exception for clock changes and passed it.
2. **Payment types other than cash or card in 2012 (A3.5).** The earlier code used the fare and tip of
   these trips as receipts. Here they are not `receipts_ok`. Of the 301,189 records, 188,061 are "no
   charge", 64,382 "dispute" and 48,746 "unknown".

3. **Diverted flights (B6)** count as cancelled; the earlier code did not count them.
4. **Clock changes (C4):** 14 hours left out instead of two days; 23,354 more events in 2011 and 19,459
   more in 2012.
5. **Next pickup (D3, D6):** a sixth class `unlocated`; `wait_minutes` missing instead of 720 for it.
6. **Receipts (F5):** a trip without a recorded distance is counted; 66,380 more events with twelve-hour
   receipts in 2011 and 349,935 more in 2012.

7. **Hours around (R1):** zero with an indicator instead of zero alone.
8. **Ledger (H4):** a class `unlocated`, separate from `start`.

Effect on the regressions (2011, per ten minutes of delay), measured by changing one thing at a time:

| | Earlier definitions | This package |
|---|---|---|
| Next pickup at the same airport within 60 minutes | -1.047 (0.162), reproduced exactly | -0.955 (0.156) |
| of which: more events (C4) | | -1.047 to -1.032 |
| of which: diverted flights count as cancelled (B6) | | -1.032 to -0.955 |
| Airport pickups, hours 2-5 after | 11.11 (1.35) | 10.12 (1.37) |
| of which: B6 | | 11.11 to 9.60 |
| of which: indicators instead of zero (R1) | | 9.60 to 10.32 |
| of which: more hours (C4) | | 10.32 to 10.12 |

## Open points

- **A3.5 and the receipts of a period.** Decided on 26 November 2026: trips with a "no charge",
  "dispute" or "unknown" payment are not `receipts_ok`. Measured in Part C: 22,889 events of 2012 (0.7%)
  have no twelve-hour receipts for this reason alone.
- **R1, H2, H4** were chosen while the code was written and confirmed by the author on 27 November 2026.
- Part G exists for 2011 only: the station reports for 2012 have not been downloaded.
- **Earlier results.** The results and logs of the earlier code are not part of these files. The tables of
  the paper and the supplement, in `3_results/tables/`, are written from `3_results/estimates/` by the
  analysis scripts (`Rscript 2_code/analysis/run_analysis.R exhibits`).
