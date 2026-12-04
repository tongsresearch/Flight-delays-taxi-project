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
  source(file.path(root, "2_code", "full_build.R"), local = TRUE)
  if (mode == "full") {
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
  data <- Sys.getenv("TAXI_DATA", "5_built_data")
  panels <- Sys.getenv("TAXI_PANELS", "5_built_data/panels")
  estimates <- Sys.getenv("TAXI_RESULTS", "3_results/estimates")
  years <- c("2011", "2012")
  if (mode == "analysis") {
    panel_names <- c("airport_hours", "event_panel", "flight_hours", "labour",
                     "ledger", "ledger_present", "next_pickup_regions")
    inputs <- c(as.vector(outer(panel_names, years, paste, sep = "_")),
                "far_weather_2011", "next_pickup_zones_2011")
    require_files(file.path(panels, paste0(inputs, ".rds")),
                  "Extract panels.zip into the repository root or set TAXI_PANELS to the extracted panel directory.")
    analysis_data <- file.path("2011", "flights.rds")
    measurement <- dir.exists(file.path(data, "2011", "trip_table"))
    if (measurement) {
      groups <- sprintf("group_%02d.parquet", 0:63)
      analysis_data <- c(analysis_data, file.path("2011", "trip_table", groups),
                         file.path("2011", "events", groups))
    }
    require_files(file.path(data, analysis_data),
                  "Use the bundled flights.rds. The optional measurement checks need all 2011 trip and event partitions.")
  }

  checksums <- read_checksums(root)
  if (compact_repository(root, checksums)) {
    run_dir <- new_run_directory(root, mode, TRUE)
    for (folder in c("1_raw_data", "3_results/estimates"))
      dir.create(file.path(run_dir, folder), recursive = TRUE)
    map <- "1_raw_data/taxi_zones.geojson"
    if (!file.copy("2_code", run_dir, recursive = TRUE) || !file.copy(map, file.path(run_dir, map)))
      stop("Could not stage the analysis scripts and taxi-zone map in ", run_dir, call. = FALSE)
    target <- file.path(run_dir, "3_results", "estimates")
    if (nzchar(Sys.getenv("TAXI_RESULTS")) || dir.exists(estimates)) {
      # A caller's existing estimates remain available for later runs.
      require_files(file.path(estimates, "next_pickup_zones_2011.csv"),
                    "Use a complete existing estimate directory, or unset TAXI_RESULTS to use estimates.zip.")
      csvs <- list.files(estimates, pattern = "[.]csv$", full.names = TRUE)
      if (!all(file.copy(csvs, target))) stop("Could not copy existing estimates to ", target, call. = FALSE)
    } else {
      extract_checked_zip(root, "3_results/estimates.zip", target, estimate_names(), checksums)
    }
    old_env <- Sys.getenv(c("TAXI_RESULTS", "TAXI_DATA", "TAXI_PANELS"), unset = NA_character_)
    on.exit({
      Sys.unsetenv(names(old_env)[is.na(old_env)])
      if (any(!is.na(old_env))) do.call(Sys.setenv, as.list(old_env[!is.na(old_env)]))
    }, add = TRUE)
    Sys.setenv(TAXI_RESULTS = "3_results/estimates")
    if (mode == "analysis") {
      # DuckDB also writes a spill directory under TAXI_DATA. Keep that in the
      # new run and give its readers local links to the supplied input files.
      from <- file.path(normalizePath(data, mustWork = TRUE), analysis_data)
      to <- file.path(run_dir, "5_built_data", analysis_data)
      for (folder in unique(dirname(to))) dir.create(folder, recursive = TRUE)
      linked <- suppressWarnings(file.link(from, to))
      if (any(!linked)) linked[!linked] <- suppressWarnings(file.symlink(from[!linked], to[!linked]))
      if (any(!linked) && !all(file.copy(from[!linked], to[!linked])))
        stop("Could not stage the panel-analysis inputs in ", run_dir, call. = FALSE)
      Sys.setenv(TAXI_DATA = "5_built_data", TAXI_PANELS = normalizePath(panels, mustWork = TRUE))
    }
    setwd(run_dir)
    estimates <- "3_results/estimates"
  }
  if (mode == "exhibits") {
    require_files(file.path(estimates, "next_pickup_zones_2011.csv"),
                  "Use the published estimates or set TAXI_RESULTS to an existing estimate directory.")
    run(analysis, "exhibits")
    message("Rebuilt the tables, four figures, and graphical abstract. Results: ", file.path(getwd(), "3_results"))
    return(invisible(NULL))
  }
  run(analysis)
  if (measurement) {
    message("Re-estimated the analysis, including the three Section 8 measurement checks, and rebuilt the exhibits.")
  } else {
    message("Re-estimated the panel analysis and rebuilt the exhibits. The three Section 8 measurement checks were skipped because the 2011 trip table is absent. Their bundled CSVs were not re-estimated. Use full mode to reproduce those checks.")
  }
})()
