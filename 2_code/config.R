# config.R — folders, constants and helpers shared by every script. Sourced, never run on its own.
# Every script is run from the package folder:   Rscript 2_code/build/01_import.R 2011
#
# This file grows one step at a time: a constant is added here when the step that needs it is written.
suppressPackageStartupMessages({
  library(data.table)
  library(DBI)
  library(duckdb)
})
stopifnot(file.exists('2_code/config.R'))   # the working directory must be the package folder
setDTthreads(4)

# ---- folders ---------------------------------------------------------------------------------------
RAW      <- '1_raw_data'           # flight records, weather reports, taxi zones, airport time zones
# FOIL2011.zip and FOIL2012.zip, the trip records as released by the TLC: in 1_raw_data/ when one of them is there (as in
# the replication package), otherwise in the folder above the package folder
FOIL_DIR <- if (any(file.exists(file.path(RAW, c('FOIL2011.zip', 'FOIL2012.zip'))))) RAW else '..'
DATA     <- Sys.getenv('TAXI_DATA', '5_built_data')     # large intermediate files, one folder per year
PANELS   <- Sys.getenv('TAXI_PANELS', '5_built_data/panels') # the tidy panels the regressions read
year_dir <- function(yr, ...) file.path(DATA, yr, ...)

# ---- constants -------------------------------------------------------------------------------------
YEARS    <- c('2011', '2012')
AIRPORTS <- c('JFK', 'LGA')
NY    <- 'America/New_York'
HOUR  <- 3600

# The Sundays on which New York clocks go forward (02:00 becomes 03:00) and back (02:00 becomes 01:00).
CLOCK_CHANGE <- list(
  '2011' = c(forward = '2011-03-13', back = '2011-11-06'),
  '2012' = c(forward = '2012-03-11', back = '2012-11-04'))

FARE_RISE <- '2012-09-04'   # the metered rate and the JFK flat fare rose on this date
SANDY     <- as.Date(c('2012-10-27', '2012-11-11'))   # Hurricane Sandy: these days are left out (pre-analysis note)

STAGING_BUCKETS <- 64L     # imported records are stored in this many groups of drivers

# ---- small helpers ---------------------------------------------------------------------------------
say <- function(...) {
  cat(format(Sys.time(), '%H:%M:%S'), ..., '\n')
  flush.console()
}

year_arg <- function() {
  yr <- commandArgs(TRUE)[1]
  stopifnot(yr %in% YEARS)
  yr
}

# New York wall-clock time (a string) -> UTC seconds, by R's time-zone database
utc <- function(local_time) as.numeric(as.POSIXct(local_time, tz = NY))

# ---- DuckDB -----------------------------------------------------------------------------------------
# SQL is written with {name} placeholders:  query(con, 'SELECT ... WHERE month = {month}', month = 3)
open_db <- function(memory = '4GB', threads = 2L, file = ':memory:') {
  con <- dbConnect(duckdb(), dbdir = file)
  spill <- file.path(DATA, 'spill')
  dir.create(spill, recursive = TRUE, showWarnings = FALSE)
  dbExecute(con, sprintf("SET memory_limit = '%s'", memory))
  dbExecute(con, sprintf('SET threads = %d', threads))
  dbExecute(con, sprintf("SET temp_directory = '%s'", spill))
  con
}

fill <- function(sql, ...) {
  values <- list(...)
  for (name in names(values)) {
    value <- values[[name]]
    if (is.numeric(value)) value <- format(value, scientific = FALSE, trim = TRUE)
    sql <- gsub(paste0('{', name, '}'), value, sql, fixed = TRUE)
  }
  stopifnot(!grepl('\\{[a-z_0-9]+\\}', sql))   # every placeholder was given a value
  sql
}

query <- function(con, sql, ...) as.data.table(dbGetQuery(con, fill(sql, ...)))
run   <- function(con, sql, ...) invisible(dbExecute(con, fill(sql, ...)))
