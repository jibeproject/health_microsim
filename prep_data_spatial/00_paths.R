# =============================================================================
# STAGE 0 — Input paths, shared by every prep_data_spatial script
#
# All inputs are read straight from the JIBE drive, so nothing needs copying
# into prep_data_spatial/data/. To point at a new model run, change the values
# in this file only; the 01/01b/01d/02 scripts source() it.
#
# Folder layout and 2021 exposure files follow scripts/process_exp.R.
# =============================================================================

# Root of the Manchester model folders. Change the drive letter if the JIBE
# share is mapped differently on your machine.
jibe_root <- "X:/HealthImpact/Data/Country/UK/JIBE/manchester"

# Model run to read
run_name  <- "health_and_accidents_140926"

input_dir <- file.path(jibe_root, "input")
run_dir   <- file.path(jibe_root, "scenOutput", run_name, "microData")

# Zone (OA) -> LSOA / LAD / IMD lookup
zone_path <- file.path(input_dir, "zoneSystem.csv")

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
home_path <- "prep_data_spatial/data/pp_exposure_home_based_2021.csv"

# Stop before any work starts if an input is missing, listing every one.
check_inputs <- function(paths) {
  missing <- paths[!file.exists(paths)]
  if (length(missing)) {
    stop("Input file(s) not found - check prep_data_spatial/00_paths.R:\n  ",
         paste(missing, collapse = "\n  "), call. = FALSE)
  }
  invisible(TRUE)
}
