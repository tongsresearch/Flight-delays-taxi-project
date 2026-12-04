# In RStudio, open RUN_ALL_FROM_RAW.R and click Source to rebuild from raw inputs.
# From a terminal, Rscript RUN_ALL_FROM_RAW.R --check verifies the prerequisites.
# RUN_ME.R defaults to exhibits. For panel analysis, use Rscript RUN_ME.R analysis
# or set options(taxi.mode = "analysis") before sourcing RUN_ME.R.

(function() {
  from_raw_entry <- FALSE
  entry <- if (from_raw_entry) "RUN_ALL_FROM_RAW.R" else "RUN_ME.R"
  # source() records its input in a call frame; Rscript passes it as --file.
  sources <- unlist(lapply(rev(sys.frames()), function(frame) {
    path <- get0("ofile", envir = frame, inherits = FALSE)
    if (is.character(path) && length(path) == 1L) path
  }), use.names = FALSE)
  cli <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
  # R on Unix may encode spaces in --file even when the shell quoted the path.
  cli[!file.exists(cli)] <- gsub("~+~", " ", cli[!file.exists(cli)], fixed = TRUE)
  args <- if (!interactive() && !length(sources) && length(cli)) commandArgs(trailingOnly = TRUE) else character()
  usage <- if (from_raw_entry) "Usage: Rscript RUN_ALL_FROM_RAW.R [--check]" else
    "Usage: Rscript RUN_ME.R [exhibits|analysis|full] (full also accepts --check)"
  if (identical(args, "--help") || identical(args, "-h")) {
    message(usage)
    return(invisible(NULL))
  }
  check_only <- "--check" %in% args
  if (check_only) args <- args[-match("--check", args)]
  mode <- if (from_raw_entry) "full" else if (length(args)) args else getOption("taxi.mode", "exhibits")
  if ((from_raw_entry && length(args) > 0L) || length(mode) != 1L ||
      !mode %in% c("exhibits", "analysis", "full") || (check_only && mode != "full")) {
    stop(usage, call. = FALSE)
  }

  scripts <- sources
  if (interactive() && requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()) {
    scripts <- c(scripts, rstudioapi::getSourceEditorContext()$path)
  }
  scripts <- c(scripts, cli)
  scripts <- c(scripts[basename(scripts) == entry], scripts)
  roots <- unique(c(dirname(scripts[nzchar(scripts)]), getwd()))
  analysis <- "2_code/analysis/run_analysis.R"
  root <- roots[file.exists(file.path(roots, analysis))][1L]
  if (is.na(root)) stop("Open ", entry, " in the extracted repository (beside 2_code/).", call. = FALSE)
  root <- normalizePath(root, mustWork = TRUE)
  old_wd <- setwd(root)
  on.exit(setwd(old_wd), add = TRUE)
  message("Repository: ", getwd(), "\nMode: ", mode)

  packages <- c("data.table", "DBI", "duckdb", "fixest", "ggplot2", "sf", "patchwork", "ragg")
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    install <- paste(sprintf('"%s"', missing), collapse = ", ")
    stop("Required packages could not be loaded. In R, run install.packages(c(",
         install, ")) and try again.", call. = FALSE)
  }
  # Both published runners invoke Rscript by name. Use this R installation in
  # IDE sessions as well as in shells, then restore the caller's search path.
  old_path <- Sys.getenv("PATH")
  Sys.setenv(PATH = paste(R.home("bin"), old_path, sep = .Platform$path.sep))
  on.exit(Sys.setenv(PATH = old_path), add = TRUE)
  if (mode == "full") {
    source(file.path(root, "2_code", "full_build.R"), local = TRUE)
    run_from_raw(root, check_only = check_only)
    return(invisible(NULL))
  }
  run <- function(script, task = character()) {
    status <- system2("Rscript", c(script, task))
    if (status != 0L) stop("Failed: ", paste(c(script, task), collapse = " "),
                            ". See the step log in 3_results/logs/.", call. = FALSE)
  }
  require_files <- function(paths, hint) {
    absent <- paths[!file.exists(paths) | dir.exists(paths)]
    if (length(absent)) {
      stop("Missing input: ", absent[1L], if (length(absent) > 1L)
           sprintf(" (and %d more)", length(absent) - 1L), ". ", hint, call. = FALSE)
    }
  }

  require_files("1_raw_data/taxi_zones.geojson", "Use the repository's 1_raw_data folder.")
  if (mode == "exhibits") {
    estimates <- Sys.getenv("TAXI_RESULTS", "3_results/estimates")
    require_files(file.path(estimates, "next_pickup_zones_2011.csv"),
                  "Use the published estimates in 3_results/estimates/ or set TAXI_RESULTS.")
    run(analysis, "exhibits")
    message("Rebuilt the tables, four figures, and graphical abstract from the saved estimates. See 3_results/tables/ and 3_results/figures/.")
    return(invisible(NULL))
  }

  data <- Sys.getenv("TAXI_DATA", "5_built_data")
  panels <- Sys.getenv("TAXI_PANELS", "5_built_data/panels")
  years <- c("2011", "2012")

  panel_names <- c("airport_hours", "event_panel", "flight_hours", "labour",
                   "ledger", "ledger_present", "next_pickup_regions")
  inputs <- c(as.vector(outer(panel_names, years, paste, sep = "_")),
              "far_weather_2011", "next_pickup_zones_2011")
  require_files(file.path(panels, paste0(inputs, ".rds")),
                "Extract panels.zip into the repository root or set TAXI_PANELS to the extracted panel directory.")
  require_files(file.path(data, "2011", "flights.rds"),
                "Use the bundled 2011 flight file or rebuild the data.")
  trips <- file.path(data, "2011", "trip_table")
  measurement <- file.exists(trips)
  if (measurement) {
    groups <- sprintf("group_%02d.parquet", 0:63)
    require_files(file.path(trips, groups), "The measurement checks need the full 2011 trip table. Use full mode to build it.")
    require_files(file.path(data, "2011", "events", groups), "Extract events.zip in the repository root or build the 2011 events.")
  }
  run(analysis)
  if (measurement) {
    message("Re-estimated the analysis, including the three Section 8 measurement checks, and rebuilt the exhibits.")
  } else {
    message("Re-estimated the panel analysis and rebuilt the exhibits. The three Section 8 measurement checks were skipped because the 2011 trip table is absent. Their bundled CSVs were not re-estimated. Use full mode to reproduce those checks.")
  }
})()
