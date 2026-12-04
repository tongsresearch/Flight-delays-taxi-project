# Start with the original records and an empty output directory. The numbered
# scripts own the data definitions, estimation and exhibit production.
run_from_raw <- function(root, check_only = FALSE) {
  root <- normalizePath(root, mustWork = TRUE)
  years <- c("2011", "2012")
  fail <- function(...) stop(..., call. = FALSE)
  if (.Platform$OS.type == "windows")
    fail("The raw import uses POSIX grep and sed. Run it in macOS, Linux, or WSL with Linux R.")
  seven_candidates <- c(Sys.which("7z"), "/opt/homebrew/bin/7z", "/usr/local/bin/7z")
  seven <- seven_candidates[nzchar(seven_candidates) & file.access(seven_candidates, 1) == 0L][1L]
  if (is.na(seven)) fail("Install 7-Zip and make the 7z command available on PATH.")
  for (tool in c("grep", "sed")) {
    if (!nzchar(Sys.which(tool))) fail("The raw import requires ", tool, " on PATH.")
  }

  # The last location is the author's distribution layout. Public downloads
  # normally put the archives directly in 1_raw_data/.
  archives <- paste0("FOIL", years, ".zip")
  paths <- c(file.path(root, "1_raw_data"), dirname(root))
  if (basename(dirname(root)) == "github_upload")
    paths <- c(paths, dirname(dirname(root)))
  archive_paths <- vapply(archives, function(name) {
    candidates <- file.path(paths, name)
    found <- candidates[file.exists(candidates) & !dir.exists(candidates)]
    if (!length(found)) fail("Missing ", name, ". Download it from the Illinois Data Bank (see README.md) and place it in 1_raw_data/.")
    found[1L]
  }, character(1))
  archive_sha <- c("24d5a86c12ed9dba434c92347ff5c8dcdb10a3382db990e44cdc70d98cbec015",
                   "7c9fc594fd166efe5aadb72dd1d1c335f64f4a21e5d6072d893cf8974d611384")
  manifest <- file.path(root, "SHA256SUMS.txt")
  if (!file.exists(manifest)) fail("Missing SHA256SUMS.txt in the repository root.")
  lines <- grep("^[[:xdigit:]]{64}  1_raw_data/.*[.](csv|geojson|parquet)$",
                readLines(manifest, warn = FALSE), value = TRUE)
  inputs <- substring(lines, 67L)
  if (length(inputs) != 91L || anyDuplicated(inputs) ||
      any(!grepl("^1_raw_data/([A-Za-z0-9_]+/)*[A-Za-z0-9_.-]+$", inputs)))
    fail("Expected 91 distinct raw data files in SHA256SUMS.txt. Use the manifest distributed with this paper.")

  build_steps <- c("01_import", "02_driver_trips", "03_mark_trips", "04_link_trips",
                   "05_screen_trips", "06_screen_amounts", "07_flights", "08_events",
                   "09_event_panel", "10_labour", "11_airport_hours", "12_far_weather",
                   "13_next_pickup_regions")
  # Snapshot source code separately from inputs and outputs.
  analysis_scripts <- c("functions", "run_analysis", "01_setting", "02_sample", "03_identification",
                        "04_airport_hours", "05_next_pickup", "06_receipts", "07_pickup_paths",
                        "08_long_delays", "09_disruptions", "10_allocation", "11_weather_peak",
                        "12_measurement", "S1_descriptives", "S2_second_year", "S3_far_weather",
                        "S4_welfare", "GA_graphical_abstract")
  scripts <- c("2_code/config.R", file.path("2_code/build", paste0(c(build_steps, "run_build"), ".R")),
               file.path("2_code/analysis", paste0(analysis_scripts, ".R")))
  require_files <- function(files) {
    info <- file.info(files)
    bad <- files[is.na(info$size) | info$isdir | info$size == 0]
    if (length(bad)) fail("Missing or empty file: ", bad[1L])
  }
  require_files(file.path(root, c(scripts, inputs)))
  require_files(archive_paths)
  check_sha <- function(files, expected) {
    if ("sha256sum" %in% getNamespaceExports("tools")) {
      actual <- tools::sha256sum(files)
    } else if (requireNamespace("digest", quietly = TRUE)) {
      actual <- vapply(files, digest::digest, character(1), algo = "sha256",
                       file = TRUE, serialize = FALSE)
    } else {
      fail("SHA-256 verification requires R with tools::sha256sum or the R package digest.")
    }
    bad <- files[is.na(actual) | unname(actual) != tolower(expected)]
    if (length(bad)) fail("SHA-256 mismatch: ", bad[1L], ". Restore the original input and retry.")
  }
  message("Verifying SHA-256 for 91 data files and the two FOIL archives ...")
  check_sha(file.path(root, inputs), substring(lines, 1L, 64L))
  check_sha(unname(archive_paths), archive_sha)
  message("RAW_INPUTS_VERIFIED")
  if (check_only) return(invisible(TRUE))

  # Each invocation reserves a new directory, including after a failed run.
  output_parent <- file.path(root, "rebuild")
  dir.create(output_parent, showWarnings = FALSE)
  run_dir <- tempfile(paste0("run-", format(Sys.time(), "%Y%m%d-%H%M%S"), "-"), tmpdir = output_parent)
  if (!dir.create(run_dir)) fail("Could not create the run directory: ", run_dir)
  message("Run directory: ", run_dir)
  old_wd <- setwd(run_dir)
  on.exit(setwd(old_wd), add = TRUE)
  # The scientific scripts use relative paths in SQL and in 7-Zip arguments.
  # Pin all three data/output paths even if an earlier run set TAXI_*.
  settings <- c(PATH = paste(R.home("bin"), dirname(seven), Sys.getenv("PATH"), sep = .Platform$path.sep),
                TAXI_DATA = "5_built_data", TAXI_PANELS = "5_built_data/panels",
                TAXI_RESULTS = "3_results/estimates", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep),
                R_PROFILE_USER = "/dev/null", R_ENVIRON_USER = "/dev/null")
  old_env <- Sys.getenv(names(settings), unset = NA_character_)
  on.exit({
    Sys.unsetenv(names(old_env)[is.na(old_env)])
    do.call(Sys.setenv, as.list(old_env[!is.na(old_env)]))
  }, add = TRUE)
  do.call(Sys.setenv, as.list(settings))
  for (folder in unique(c(dirname(scripts), dirname(inputs), "3_results/logs", "5_built_data")))
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  files <- c(scripts, inputs)
  copied <- file.copy(file.path(root, files), files, overwrite = FALSE)
  if (!all(copied)) fail("Could not stage ", files[!copied][1L], " in ", run_dir)

  run_script <- function(script, arg, log) {
    message(format(Sys.time(), "%H:%M:%S"), "  ", paste(c(script, arg), collapse = " "),
            "\n  Log: ", file.path(run_dir, log))
    status <- system2("Rscript", c(script, arg), stdout = log, stderr = log)
    if (status != 0L) {
      tail_lines <- if (file.exists(log)) tail(readLines(log, warn = FALSE), 7L)
      fail("Step failed: ", paste(c(script, arg), collapse = " "),
           "\nLog: ", file.path(run_dir, log), "\n", paste(tail_lines, collapse = "\n"))
    }
  }
  last_reader <- c("02_driver_trips" = "staging", "03_mark_trips" = "driver_trips",
                   "04_link_trips" = "trips", "05_screen_trips" = "linked_trips",
                   "06_screen_amounts" = "screened_trips")
  for (year in years) {
    archive <- paste0("FOIL", year, ".zip")
    source_zip <- archive_paths[[archive]]
    local_zip <- file.path("1_raw_data", archive)
    # Link when possible. A filesystem without either link type needs at
    # most one temporary archive copy, which is released after import.
    linked <- suppressWarnings(file.symlink(source_zip, local_zip)) ||
              suppressWarnings(file.link(source_zip, local_zip))
    if (!linked) {
      message("Copying ", archive, " for this year's import (links unavailable).")
      if (!file.copy(source_zip, local_zip)) fail("Could not stage ", archive, " in ", run_dir)
    }
    steps <- build_steps[year == "2011" | build_steps != "12_far_weather"]
    for (step in steps) {
      run_script(file.path("2_code/build", paste0(step, ".R")), year,
                 file.path("3_results/logs", paste0(step, "_", year, ".log")))
      if (step == "01_import" && !linked && unlink(local_zip) != 0L)
        fail("Could not release the temporary archive copy: ", file.path(run_dir, local_zip))
      if (step %in% names(last_reader)) {
        scratch <- file.path("5_built_data", year, last_reader[[step]])
        if (dir.exists(scratch) && unlink(scratch, recursive = TRUE) != 0L)
          fail("Could not release intermediate data: ", file.path(run_dir, scratch))
      }
    }
    partitions <- sprintf("group_%02d.parquet", 0:63)
    for (folder in c("events", "trip_table"))
      require_files(file.path("5_built_data", year, folder, partitions))
  }
  run_script("2_code/analysis/run_analysis.R", character(), "3_results/logs/full_analysis.log")
  measurement_log <- "3_results/logs/analysis/12_measurement_2011.log"
  require_files(measurement_log)
  if (!any(grepl("MEASUREMENT_COMPLETE 2011", readLines(measurement_log, warn = FALSE), fixed = TRUE)))
    fail("Section 8 measurement checks did not finish. See ", file.path(run_dir, measurement_log))

  # These names are independent of the distributed result folders, which can
  # be entirely absent. All output files are checked inside this fresh run.
  paired <- c("airport_hours", "commuting_paths", "commuting_peak", "commuting_peak_support",
              "delay_bin_shares", "delay_bins", "ledger", "next_pickup", "next_pickup_all_eligible",
              "path_receipts", "receipts", "sample", "summary")
  main <- c("dropoff_timing", "far_weather_iv", "identification", "measurement", "measurement_support",
            "next_pickup_zones", "receipts_by_hour", "setting", "severe_delay_paths")
  estimates <- c(as.vector(outer(paired, years, paste, sep = "_")), paste0(main, "_2011"),
                 "prespecified_2012", "two_years")
  tables <- c("airport", "bins", "bins_2012", "crossyear_compact", "disruptions", "iv", "ledger",
              "matching", "pathincome", "receipts", "sample", "suppdesc", "weather_main", "welfare_scenarios")
  figures <- c("fig_airport_hours.pdf", "fig_next_pickup_zones.pdf", "fig_severe_delay_paths.pdf",
               "fig_table4_receipts.pdf", "graphical_abstract.tif")
  require_files(c(file.path("3_results/estimates", paste0(estimates, ".csv")),
                  file.path("3_results/tables", paste0(tables, ".tex")), file.path("3_results/figures", figures)))
  message("FULL_REBUILD_COMPLETE\n37 estimate CSVs, 14 tables, four figures and the graphical abstract.\nResults: ",
          file.path(run_dir, "3_results"))
  invisible(run_dir)
}
