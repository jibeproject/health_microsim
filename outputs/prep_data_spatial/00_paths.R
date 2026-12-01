# =============================================================================
# outputs/prep_data_spatial/00_paths.R
# STAGE 0 — Input paths, shared by every prep_data_spatial script
#
# All inputs are read straight from the JIBE drive, so nothing needs copying
# into outputs/prep_data_spatial/data/. The 01/01b/01d/01e/02 scripts source() it.
# The shared drive, the model run and the zone system come from config/
# (paths.R and run_config.R), the same settings as every other script: to point
# at a new model run, change RUN_NAME in config/run_config.R. The run's
# scenario-specific 2021 exposure files are named below.
#
# Folder layout and 2021 exposure files follow outputs/process_exp.R.
# =============================================================================

source(here::here("config/run_config.R"))   # MANCHESTER_ROOT, RUN_NAME, ZONES_FILE

# Root of the Manchester model folders on the shared drive (config/paths.R:
# a different drive letter is set there, not here)
jibe_root <- MANCHESTER_ROOT

# Model run to read (config/run_config.R)
run_name  <- RUN_NAME

input_dir <- file.path(jibe_root, "input")
run_dir   <- file.path(jibe_root, "scenOutput", run_name, "microData")

# Zone (OA) -> LSOA / LAD / IMD lookup
zone_path <- ZONES_FILE   # the one zone file all scripts use (config/paths.R)

# 2021 synthetic population. 2021 is the base year, so it is the same in every
# scenario: read it from the reference run.
pop_dir <- file.path(run_dir, "reference", "microData")
pp_path <- file.path(pop_dir, "pp_2021.csv")
hh_path <- file.path(pop_dir, "hh_2021.csv")
dd_path <- file.path(pop_dir, "dd_2021.csv")

# Scenario-specific 2021 exposures: the same files scripts/process_exp.R uses
# to replace the default microData/<scenario>/microData/pp_exposure_2021.csv.
# Names are the scenario labels the app uses.
scenarios <- c(
  base       = file.path(input_dir, "health", "pp_exposure_2021_base_160926.csv"),
  goDutch    = file.path(input_dir, "health", "pp_exposure_2021_goDutch_170926.csv"),
  green      = file.path(input_dir, "health", "pp_exposure_2021_green_140926.csv"),
  safeStreet = file.path(input_dir, "health", "pp_exposure_2021_safeStreet_140926.csv")
)

# Home-based 2021 exposures (reference scenario only): exposure at the home
# location, shown in the app for comparison with the total exposures above.
# Unzip pp_exposure_home_based_2021.zip so the .csv sits at this path.
home_path <- here::here("outputs/prep_data_spatial/data/pp_exposure_home_based_2021.csv")

# Stop before any work starts if an input is missing, listing every one.
check_inputs <- function(paths) {
  missing <- paths[!file.exists(paths)]
  if (length(missing)) {
    stop("Input file(s) not found - check outputs/prep_data_spatial/00_paths.R:\n  ",
         paste(missing, collapse = "\n  "), call. = FALSE)
  }
  invisible(TRUE)
}
