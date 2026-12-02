###############################################################################
## config/run_config.R
##
## The Java model run that the health scripts work on, set once here. Sourced
## by data_prep/manchester/run_pifs.R, data_prep/manchester/transitions_calibration.R,
## engine/run_microsim.R, outputs/process_all_data.R and outputs/process_exp.R,
## so the PIFs, the PIF-adjusted rates, the microsimulation and the app's
## health and exposure data all come from the same run. (Trips do not: see
## outputs/process_trips.R.)
##
## For a new run, change RUN_NAME, then re-run, in order:
##   0. (once per synthetic population) data_prep/manchester/assign_prevalence.R,
##      and set BASE_PREVALENCE_FILE below to the file it writes
##   1. data_prep/manchester/run_pifs.R                PIFs from the run's reference RRs
##   2. data_prep/manchester/transitions_calibration.R rates (rate = rate_raw x (1 - PAF))
##   3. engine/run_microsim.R                          microsimulation
##   4. outputs/process_all_data.R, outputs/process_exp.R   health and exposure data for the app
##      (process_all_data.R also needs SRC_FILE, the run's all_data parquet, set in it)
## The files written in steps 1 and 2 carry RUN_NAME in their names, so a
## script fails (file not found) rather than silently using another run's file.
##
## The location of the shared drive (JIBE_ROOT) is set in config/paths.R.
###############################################################################

library(here)
source(here("config/paths.R"))           # JIBE_ROOT, MANCHESTER_ROOT, LOCAL_DATA

RUN_NAME <- "261126_normalisation"   # folder under scenOutput/ of the Java run

RUN_DIR <- file.path(MANCHESTER_ROOT, "scenOutput", RUN_NAME)
RR_ROOT <- file.path(RUN_DIR, "exposures")   # one folder per scenario, with pp_rr_2021.csv (or .parquet)
REF_SCENARIO <- "latest_base"                # folder of the reference scenario under exposures/

# Java person-level RRs of a scenario: the .parquet if it is there (much faster
# to read), otherwise the .csv
rr_file <- function(scen) {
  pq <- file.path(RR_ROOT, scen, "pp_rr_2021.parquet")
  ifelse(file.exists(pq), pq, file.path(RR_ROOT, scen, "pp_rr_2021.csv"))
}

# Read a pp_rr file, .parquet or .csv, optionally only some columns
read_pp_rr <- function(path, cols = NULL) {
  if (!file.exists(path)) stop("No RR file: ", path, call. = FALSE)
  if (grepl("\\.parquet$", path)) {
    if (!requireNamespace("arrow", quietly = TRUE)) stop("The arrow package is needed to read ", path, call. = FALSE)
    x <- if (is.null(cols)) arrow::read_parquet(path) else arrow::read_parquet(path, col_select = dplyr::all_of(cols))
    tibble::as_tibble(x)
  } else {
    if (is.null(cols)) readr::read_csv(path, show_col_types = FALSE)
    else readr::read_csv(path, col_select = dplyr::all_of(cols), show_col_types = FALSE)
  }
}

HEALTH_PROCESSED <- here("manchester/health/processed")
PIFS_FILE  <- file.path(HEALTH_PROCESSED, paste0("pifs_reference_", RUN_NAME, ".csv"))                 # run_pifs.R
RATES_FILE <- file.path(HEALTH_PROCESSED, paste0("health_transitions_manchester_", RUN_NAME, ".csv"))  # transitions_calibration.R

# Diseases at the start, per person (data_prep/manchester/assign_prevalence.R writes
# base_prevalence_id_clean_<ddmmyy>.csv): set the date of the file to use. Read by
# run_pifs.R and run_microsim.R, so the PIFs and the microsimulation start from the
# same people with the same diseases. It depends on the synthetic population,
# not on the Java run.
BASE_PREVALENCE_FILE <- file.path(HEALTH_PROCESSED, "base_prevalence_id_clean_011226.csv")
