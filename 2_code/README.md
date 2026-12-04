# Replication code

Open [RUN_ALL_FROM_RAW.R](../RUN_ALL_FROM_RAW.R) in RStudio and click **Source** to build both years from the raw inputs, estimate every regression and regenerate the tables and figures. To redraw the exhibits using the supplied estimates and taxi-zone boundaries, open [RUN_ME.R](../RUN_ME.R) and click **Source**. The console prints the new run directory, located in a sibling folder whose name ends in `-runs`. The [repository README](../README.md) gives setup instructions.

[Data construction](DATA_CLEANING.md) documents trip screens, linkage rules and sample formation. [Regression specifications](REGRESSIONS.md) describes the drop-off and airport-hour models, airport weights, clustering and allocation shares. The [pre-analysis note](PREANALYSIS_2026_11_09.md) records the original criteria for the 2012 comparison.

## Analysis scripts and exhibits

Equation (1) follows airport activity over clock hours. Equation (2) follows drivers after an airport drop-off. Within a full run, the analysis scripts write estimates to `3_results/estimates/` and step logs to `3_results/logs/analysis/`. Their `exhibits` steps read the estimates and generate the LaTeX tables and figures in `3_results/tables/` and `3_results/figures/`. The second-year exhibit step also computes the cross-year tests and scores the prespecified criteria from the annual estimates.

In the public download, each CSV named below is a file inside `estimates.zip`. Build logs and the `analysis/` log folder are inside `logs.zip`. [Reference estimates](../3_results/estimates.zip) · [Reference logs](../3_results/logs.zip)

| Exhibit or analysis | Script | Estimation year | Calculation | Outputs |
|---|---|---|---|---|
| Equations (1) and (2) | `analysis/functions.R` | — | the two estimators; flights in the hours around; the groups of drop-offs that several tables use; the table writer | (sourced) |
| **Figure 1** | `analysis/01_setting.R` | 2011 | no regression: flights scheduled, arrived and late; next pickups by taxi zone | `setting_2011.csv`, `next_pickup_zones_2011.csv`; `fig_next_pickup_zones.pdf` |
| **Table 1** | `analysis/02_sample.R` | both years | no regression: the samples; n, mean, sd and percentiles of the variables | `sample_<year>.csv`, `summary_<year>.csv`; `sample.tex` |
| Identification checks | `analysis/03_identification.R` | 2011 | eq. (2) without the calendar-hour effect; outcomes fixed before the drop-off; entry into the cohort | `identification_2011.csv` |
| **Table 2**, **Figure 2** | `analysis/04_airport_hours.R` | both years | eq. (1): pickups, landings, receipts and tips of the airport, hour by hour around a scheduled hour | `airport_hours_<year>.csv`; `airport.tex`, `fig_airport_hours.pdf` |
| **Table 3** | `analysis/05_next_pickup.R` | both years | eq. (2): where the next pickup is, with no time limit and within 60 minutes | `next_pickup_<year>.csv`; `matching.tex` |
| **Table 4**, **Figure 3** | `analysis/06_receipts.R` | both years | eq. (2): receipts by time, by place of pickup, by margin; hour by hour (2011) | `receipts_<year>.csv`, `receipts_by_hour_2011.csv`; `receipts.tex`, `fig_table4_receipts.pdf` |
| **Table 5** | `analysis/07_pickup_paths.R` | both years | eq. (2) for the two next-pickup paths together: receipts, and the difference between the paths | `path_receipts_<year>.csv`; `pathincome.tex` |
| **Table 6**, **Figure 4** | `analysis/08_long_delays.R` | both years | eq. (2) with delay in bins (the layout of the table is `write_bins_table` in `functions.R`, which Table S3 shares); mean receipts after a drop-off in a severely delayed hour (2011) | `delay_bins_<year>.csv`, `delay_bin_shares_<year>.csv`, `severe_delay_paths_2011.csv`; `bins.tex`, `fig_severe_delay_paths.pdf` |
| **Table 7** | `analysis/09_disruptions.R` | 2011 | Table 7 is read off the regression of script 04; eq. (2) with the delays of the hours around | `dropoff_timing_2011.csv`; `disruptions.tex` |
| **Table 8** | `analysis/10_allocation.R` | both years | eq. (1) by class of pickup: who collects the business that comes back, with shares | `ledger_<year>.csv`; `ledger.tex` |
| **Table 9** | `analysis/11_weather_peak.R` | both years | eq. (2) by local weather and commuting period: all drop-offs, and the two next-pickup paths | `commuting_peak_<year>.csv`, `commuting_peak_support_<year>.csv`, `commuting_paths_<year>.csv`; `weather_main.tex` |
| Measurement checks | `analysis/12_measurement.R` | 2011 | eq. (2): receipts with the surcharge; unlocated records at their recorded place; without high-volume driver identifiers | `measurement_2011.csv`, `measurement_support_2011.csv` |
| **Table S1** | `analysis/S1_descriptives.R` | — | Summarizes `summary_<year>.csv` | `suppdesc.tex` |
| **Table S2**, **Table S3** | `analysis/S2_second_year.R` | both years | eq. (2) for the next pickup on all eligible drop-offs; 2011 next to 2012, and Table 6 for 2012, from the results of scripts 04 to 11 | `next_pickup_all_eligible_<year>.csv`, `two_years.csv`, `prespecified_2012.csv`; `crossyear_compact.tex`, `bins_2012.tex` |
| **Table S4** | `analysis/S3_far_weather.R` | 2011 | first stage, reduced form and two-stage least squares, by airport | `far_weather_iv_2011.csv`; `iv.tex` |
| **Table S5** | `analysis/S4_welfare.R` | — | Summarizes the results of scripts 04 and 10 | `welfare_scenarios.tex` |
| Graphical abstract | `analysis/GA_graphical_abstract.R` | — | Plots the results of scripts 04, 06 and 10 | `graphical_abstract.tif` |
| Section 3.3 | [`analysis/gate_timing.R`](analysis/gate_timing.R) | 2011 | Gate timing and pickups in the hours before scheduled arrival | `gate_timing_2011.csv` |
| Section 5.4 | [`analysis/hours_2_to_12.R`](analysis/hours_2_to_12.R) | 2011 | Change in the severe-delay receipts gap after hour two | `hours_2_to_12_2011.csv` |
| Section 7 | [`analysis/weather_peak_contrasts.R`](analysis/weather_peak_contrasts.R) | 2011 | Contrasts within and across weather and commuting periods | `weather_peak_panel_A_2011.csv`, `weather_peak_panel_B_2011.csv` |
| Section 7 | [`analysis/weather_peak_later.R`](analysis/weather_peak_later.R) | 2011 | Receipts from trips starting after hour two and by hour twelve | `weather_peak_later_2011.csv` |

## Numbers in the manuscript

The [numeric source index](number_sources.tsv) traces each indexed LaTeX result key to its source CSV. The `source` column gives the path within a full run. Its filename identifies the matching member of the published reference archive. The JSON field `where` identifies a unique row and `column` identifies its source value. Multiplying `raw_value` by `scale` and rounding to `digits` decimal places gives `printed_value`. The `csv_sha256` field identifies the exact CSV used for that entry. The table and figure files can be located in the exhibit catalog above.

## Building the data

The table follows the order in `2_code/build/run_build.R` and shows paths within a full run. The launcher stages the `flights/`, `weather/` and `asos/` inputs from the bundled archive. Unqualified intermediate paths are under `5_built_data/<year>/`. Settings and paths are defined in `2_code/config.R`. [Flight and weather inputs](../1_raw_data/flight_and_weather.zip)

| Step | Script | Reads | Writes |
|---|---|---|---|
| 1 | `build/01_import.R` | `FOIL<year>.zip`, in `1_raw_data/` or in the folder above | `staging/` — every trip record, trip and fare files paired, times in UTC |
| 2 | `build/02_driver_trips.R` | `staging/` | `driver_trips/` — each driver's trips in order, numbered |
| 3 | `build/03_mark_trips.R` | `driver_trips/` | `trips/` — was each value recorded; the next trip |
| 4 | `build/04_link_trips.R` | `trips/`, `1_raw_data/taxi_zones.geojson` | `linked_trips/` — place, order believable, time to the next trip |
| 5 | `build/05_screen_trips.R` | `linked_trips/` | `screened_trips/` — is the trip physically believable: `trip_ok` |
| 6 | `build/06_screen_amounts.R` | `screened_trips/` | `trip_table/` — can the amounts be used: `receipts_ok`. **The finished trip table** |
| 7 | `build/07_flights.R` | `1_raw_data/flights/`, `1_raw_data/airport_timezones.csv` | `5_built_data/panels/flight_hours_<year>.rds` — one row per airport and hour; `flights.rds` — one row per scheduled flight |
| 8 | `build/08_events.R` | `trip_table/` | `events/` — one row per airport drop-off, with the next pickup and receipts |
| 9 | `build/09_event_panel.R` | `events/`, flight hours, `1_raw_data/weather/` | `5_built_data/panels/event_panel_<year>.rds` — **the event panel**; `sample_flow.csv` |
| 10 | `build/10_labour.R` | `trip_table/`, `events/`, event panel | `5_built_data/panels/labour_<year>.rds` — shifts, later pickups, working time, speed, tip rate |
| 11 | `build/11_airport_hours.R` | `trip_table/`, event panel, flight hours | `5_built_data/panels/airport_hours_<year>.rds`, `ledger_<year>.rds`, `ledger_present_<year>.rds` |
| 12 | `build/12_far_weather.R` (2011) | `flights.rds`, `1_raw_data/asos/2011/`, `1_raw_data/airport_timezones.csv` | `5_built_data/panels/far_weather_2011.rds` — the instrument |
| 13 | `build/13_next_pickup_regions.R` | `events/`, `trip_table/`, event panel, `1_raw_data/taxi_zones.geojson` | `5_built_data/panels/next_pickup_regions_<year>.rds` — the borough of the next pickup; `next_pickup_zones_<year>.rds` — counts by taxi zone |
