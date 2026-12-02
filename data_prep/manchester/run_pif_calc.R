# ============================================================
# Run the PIF calculation and write the pifs CSV.
#
#   pp_rr_2021.csv            (synthetic population + exposure RRs,
#        |                     one file per scenario, from SILO)
#        |  calculate_pif()   [functions/pif_calc.R]
#        v
#   pifs_<scenario>_<RUN_TAG>.csv   (sex_age_group x imd_decile x outcome,
#        |                           plus pooled imd_decile = NA rows)
#        |  data_prep/manchester/transitions_calibration.R  (PATHS$pifs)
#        v
#   calibrated transition rates
#
# Only the reference scenario is needed to calibrate the
# transition rates. The other scenarios are here because scenario
# PIFs are what the scenario comparison plots need.
#
# Run:  Rscript data_prep/manchester/run_pif_calc.R              # SCENARIOS_TO_RUN below
#       Rscript data_prep/manchester/run_pif_calc.R reference green
# ============================================================

library(data.table)
library(dplyr)
library(readr)
library(here)

source(here("data_prep/manchester/functions/pif_calc.R"))
# BASE_PREVALENCE_FILE: diseases at the start, which calculate_pif() now reads
# (the same file run_pifs.R and the microsimulation use)
source(here("config/run_config.R"))

# ------------------------------------------------------------
# Config
# ------------------------------------------------------------

# The SILO run, and where its person-level RRs are, come from
# config/run_config.R (RUN_NAME, RR_ROOT, REF_SCENARIO, rr_file()); the
# output file names carry RUN_NAME, so PIFs from different runs never
# overwrite each other.
RUN_TAG <- RUN_NAME

# label (used in the output file name) = folder under RR_ROOT. The reference
# scenario is the one calibration consumes; add the other scenarios' folders
# under exposures/ for scenario PIFs, e.g. green = "latest_green".
SCENARIOS <- c(
  reference = REF_SCENARIO
)

# Baseline only by default: that is the one calibration consumes.
# Set to names(SCENARIOS) to produce the full scenario set.
SCENARIOS_TO_RUN <- "reference"

OUT_DIR <- here("manchester/health/processed")

# Smoke test on a random subset of people. NULL = full population
# (~2.8M). Anything else gives PIFs that are NOT fit for use: the
# IMD-stratified cells go sparse and the PIF estimates get noisy.
# Also settable without editing:  PIF_SAMPLE_N=50000 Rscript data_prep/manchester/run_pif_calc.R
SAMPLE_N <- NULL
if (nzchar(Sys.getenv("PIF_SAMPLE_N"))) {
  SAMPLE_N <- as.integer(Sys.getenv("PIF_SAMPLE_N"))
}

# Command-line scenarios override SCENARIOS_TO_RUN
cli_args <- commandArgs(trailingOnly = TRUE)
if (length(cli_args) > 0) SCENARIOS_TO_RUN <- cli_args

unknown <- setdiff(SCENARIOS_TO_RUN, names(SCENARIOS))
if (length(unknown)) {
  stop("Unknown scenario(s): ", paste(unknown, collapse = ", "),
       "\nKnown: ", paste(names(SCENARIOS), collapse = ", "))
}

# ------------------------------------------------------------
# Read only the columns calculate_pif() uses.
# pp_rr_2021.csv is ~1 GB with ~35 unused SILO columns (hhid,
# occupation, income, ...); dropping them at read time keeps the
# pivot_longer inside calculate_pif() from running out of memory.
# ------------------------------------------------------------
read_pp_rr_for_pifs <- function(path) {
  if (!file.exists(path)) {
    stop("Synthetic population with RRs not found:\n  ", path,
         "\nCheck RR_ROOT / REF_SCENARIO in config/run_config.R and SCENARIOS ",
         "at the top of this script, and that the shared drive is mounted.")
  }

  all_cols  <- names(fread(path, nrows = 0))
  keep_cols <- c("id", "age", "gender", "zone",
                 grep("^rr_", all_cols, ignore.case = TRUE, value = TRUE))

  missing <- setdiff(c("id", "age", "gender", "zone"), all_cols)
  if (length(missing)) {
    stop("pp_rr file is missing required column(s): ",
         paste(missing, collapse = ", "), "\n  ", path)
  }
  if (length(keep_cols) == 4L) {
    stop("pp_rr file has no rr_* columns, so every PIF would be 0:\n  ", path)
  }

  dt <- fread(path, select = keep_cols, showProgress = FALSE)

  if (!is.null(SAMPLE_N) && SAMPLE_N < nrow(dt)) {
    set.seed(1)
    dt <- dt[sample(.N, SAMPLE_N)]
    warning("SAMPLE_N is set: PIFs are from a ", SAMPLE_N,
            "-person sample and are for testing only.", call. = FALSE)
  }

  as.data.frame(dt)
}

# ------------------------------------------------------------
# The same guards transitions_calibration.R applies, so a bad PIF
# table fails here rather than silently leaving rate == rate_raw.
# ------------------------------------------------------------
check_pifs <- function(pifs, scenario) {
  if (!"imd_decile" %in% names(pifs)) {
    stop("[", scenario, "] no imd_decile column in the PIF table.")
  }
  if (!"paf_combined_traditional" %in% names(pifs)) {
    stop("[", scenario, "] no paf_combined_traditional column in the PIF table.")
  }
  if (sum(is.na(pifs$imd_decile)) == 0L) {
    stop("[", scenario, "] no pooled (imd_decile = NA) rows; calibration has ",
         "no fallback for sparse age x sex x IMD cells.")
  }

  paf <- pifs$paf_combined_traditional
  if (all(is.na(paf)) || max(abs(paf), na.rm = TRUE) < 1e-12) {
    stop("[", scenario, "] all PIFs are NA or zero, so calibrated rates would ",
         "equal raw rates. Check that the rr_* columns in the pp_rr file are ",
         "not all 1.")
  }
  invisible(TRUE)
}

# ------------------------------------------------------------
# Run
# ------------------------------------------------------------
if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

out_paths <- character(0)

for (scen in SCENARIOS_TO_RUN) {

  in_path  <- rr_file(SCENARIOS[[scen]])
  # A sampled run is a test, so it must never land on the filename the
  # calibration reads.
  suffix   <- if (is.null(SAMPLE_N)) "" else paste0("_sample", SAMPLE_N)
  out_path <- file.path(OUT_DIR,
                        paste0("pifs_", scen, "_", RUN_TAG, suffix, ".csv"))

  message("\n=== ", scen, " ===")
  message("in : ", in_path)

  t0 <- Sys.time()
  synth_pop <- read_pp_rr_for_pifs(in_path)
  message("read ", format(nrow(synth_pop), big.mark = ","), " people x ",
          ncol(synth_pop), " cols in ",
          round(difftime(Sys.time(), t0, units = "mins"), 1), " min")

  pifs <- calculate_pif(synth_pop, BASE_PREVALENCE_FILE)

  rm(synth_pop); gc(verbose = FALSE)

  check_pifs(pifs, scen)

  pifs$run_name <- RUN_NAME       # provenance, checked by transitions_calibration.R
  pifs$rr_file  <- in_path        # the RR file the PIFs come from (also checked)
  write_csv(pifs, out_path)
  out_paths <- c(out_paths, out_path)

  message("out: ", out_path, "  (", nrow(pifs), " rows, ",
          round(difftime(Sys.time(), t0, units = "mins"), 1), " min total)")

  # Combined PIF by outcome, pooled rows only, weighted by population
  # so it reads as "share of this outcome attributable to the modelled
  # exposures across GM" rather than an average of unequal cells.
  summary_tbl <- pifs %>%
    filter(is.na(imd_decile)) %>%
    group_by(outcome) %>%
    summarise(
      pop            = sum(total_pop, na.rm = TRUE),
      paf_combined   = sum(paf_combined_traditional * total_pop, na.rm = TRUE) /
                       sum(total_pop, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(desc(paf_combined))

  message("pooled combined PIF by outcome:")
  print(as.data.frame(summary_tbl), row.names = FALSE)
}

message("\nWrote:\n  ", paste(out_paths, collapse = "\n  "))
message("\nTo calibrate transition rates with these, point PATHS$pifs in ",
        "data_prep/manchester/transitions_calibration.R at the reference file above.")
