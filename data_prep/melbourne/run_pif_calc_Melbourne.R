# ============================================================
# Run the PIF calculation for Melbourne and write the pifs CSV.
#
#   pp_rr_<YEAR>.csv          (synthetic population + exposure RRs, from SILO)
#        |  calculate_pif_melbourne()   [functions/pif_calc_Melbourne.R]
#        v
#   pifs_<scenario>_<RUN_TAG>.csv   (sex_age_group x irsd_quintile x outcome,
#        |                           plus pooled irsd_quintile = NA rows)
#        |  data_prep/melbourne/transitions_calibration_Melbourne.R
#        v
#   calibrated transition rates
#
# Differences from the Manchester runner:
#   - path is {region}/scenOutput/{scenario}/pp_rr_YEAR.csv, with NO
#     microData level (the Manchester layout has one)
#   - deprivation column is irsd_quintile (1..5), not imd_decile (1..10)
#   - YEAR 2018
#
# Only the reference scenario is needed to calibrate. Others are here
# because the scenario comparison plots need their PIFs.
#
# Run:  Rscript data_prep/melbourne/run_pif_calc_Melbourne.R
#       Rscript data_prep/melbourne/run_pif_calc_Melbourne.R base green
# ============================================================

library(data.table); library(dplyr); library(readr); library(here)
source(here("data_prep/melbourne/functions/pif_calc_Melbourne.R"))

# ------------------------------------------------------------ config -------
STUDY_REGION <- "melbourne"
RUN_DIR <- here(STUDY_REGION, "scenOutput")
RUN_TAG <- "base20260819"
YEAR    <- 2018

# names() are the labels used on the command line and in output filenames;
# values are the actual scenario folder names under scenOutput/
SCENARIOS <- c(base = "base - 2026-08-10")

SCENARIOS_TO_RUN <- "base"
OUT_DIR <- here(STUDY_REGION, "preprocessing/health/processed")

# Smoke test on a random subset. NULL = full population (~4.2M). Anything else
# gives PIFs that are NOT fit for use: the quintile-stratified cells go sparse.
#   PIF_SAMPLE_N=50000 Rscript data_prep/melbourne/run_pif_calc_Melbourne.R
SAMPLE_N <- if (nzchar(Sys.getenv("PIF_SAMPLE_N")))
  as.integer(Sys.getenv("PIF_SAMPLE_N")) else NULL

cli <- commandArgs(trailingOnly = TRUE)
if (length(cli)) SCENARIOS_TO_RUN <- cli
unknown <- setdiff(SCENARIOS_TO_RUN, names(SCENARIOS))
if (length(unknown))
  stop("Unknown scenario(s): ", paste(unknown, collapse = ", "),
       "\nKnown: ", paste(names(SCENARIOS), collapse = ", "))

# ------------------------------------------------------------ read ---------
# pp_rr_2018.csv is ~1.4 GB with ~35 unused SILO columns. Dropping them at read
# time keeps the pivot_longer inside calculate_pif_melbourne() from running out
# of memory.
read_pp_rr <- function(path) {
  if (!file.exists(path))
    stop("Synthetic population with RRs not found:\n  ", path,
         "\nCheck RUN_DIR / SCENARIOS at the top of this script.")

  all_cols  <- names(fread(path, nrows = 0))
  keep_cols <- c("id", "age", "gender", "zone",
                 grep("^rr_", all_cols, ignore.case = TRUE, value = TRUE))

  missing <- setdiff(c("id", "age", "gender", "zone"), all_cols)
  if (length(missing))
    stop("pp_rr file is missing required column(s): ",
         paste(missing, collapse = ", "), "\n  ", path)
  if (length(keep_cols) == 4L)
    stop("pp_rr file has no rr_* columns, so every PIF would be 0:\n  ", path)

  dt <- fread(path, select = keep_cols, showProgress = FALSE)

  if (!is.null(SAMPLE_N) && SAMPLE_N < nrow(dt)) {
    set.seed(1)
    dt <- dt[sample(.N, SAMPLE_N)]
    warning("SAMPLE_N is set: PIFs are from a ", SAMPLE_N,
            "-person sample and are for testing only.", call. = FALSE)
  }
  as.data.frame(dt)
}

# The same guards the calibration applies, so a bad PIF table fails here
# rather than silently leaving rate == rate_raw.
check_pifs <- function(pifs, scenario) {
  if (!"irsd_quintile" %in% names(pifs))
    stop("[", scenario, "] no irsd_quintile column in the PIF table.")
  if (!"paf_combined_traditional" %in% names(pifs))
    stop("[", scenario, "] no paf_combined_traditional column.")
  if (sum(is.na(pifs$irsd_quintile)) == 0L)
    stop("[", scenario, "] no pooled (irsd_quintile = NA) rows; calibration ",
         "has no fallback for sparse age x sex x quintile cells.")

  paf <- pifs$paf_combined_traditional
  if (all(is.na(paf)) || max(abs(paf), na.rm = TRUE) < 1e-12)
    stop("[", scenario, "] all PIFs are NA or zero, so calibrated rates would ",
         "equal raw rates. Check the rr_* columns are not all 1.")

  q <- sort(unique(pifs$irsd_quintile[!is.na(pifs$irsd_quintile)]))
  if (!identical(as.integer(q), 1:5))
    warning("[", scenario, "] irsd_quintile values are ",
            paste(q, collapse = ","), ", expected 1..5", call. = FALSE)
  invisible(TRUE)
}

# ------------------------------------------------------------ run ----------
if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)
out_paths <- character(0)

for (scen in SCENARIOS_TO_RUN) {

  in_path  <- file.path(RUN_DIR, SCENARIOS[[scen]], paste0("pp_rr_", YEAR, ".csv"))
  # a sampled run is a test, so it must never land on the filename the
  # calibration reads
  suffix   <- if (is.null(SAMPLE_N)) "" else paste0("_sample", SAMPLE_N)
  out_path <- file.path(OUT_DIR,
                        paste0("pifs_", scen, "_", RUN_TAG, suffix, ".csv"))

  message("\n=== ", scen, " ===\nin : ", in_path)

  t0 <- Sys.time()
  synth_pop <- read_pp_rr(in_path)
  message("read ", format(nrow(synth_pop), big.mark = ","), " people x ",
          ncol(synth_pop), " cols in ",
          round(difftime(Sys.time(), t0, units = "mins"), 1), " min")

  pifs <- calculate_pif_melbourne(synth_pop, study_region = STUDY_REGION)
  rm(synth_pop); gc(verbose = FALSE)

  check_pifs(pifs, scen)
  write_csv(pifs, out_path)
  out_paths <- c(out_paths, out_path)

  message("out: ", out_path, "  (", nrow(pifs), " rows, ",
          round(difftime(Sys.time(), t0, units = "mins"), 1), " min total)")

  # Combined PIF by outcome, pooled rows only, population-weighted so it reads
  # as "share of this outcome attributable to the modelled exposures across
  # Melbourne" rather than an average of unequal cells.
  pifs %>%
    filter(is.na(irsd_quintile)) %>%
    group_by(outcome) %>%
    summarise(pop = sum(total_pop, na.rm = TRUE),
              paf_combined = sum(paf_combined_traditional * total_pop, na.rm = TRUE) /
                             sum(total_pop, na.rm = TRUE),
              .groups = "drop") %>%
    arrange(desc(paf_combined)) %>%
    as.data.frame() %>%
    print(row.names = FALSE)
}

message("\nWrote:\n  ", paste(out_paths, collapse = "\n  "))
message("\nPoint PATHS$pifs in data_prep/melbourne/transitions_calibration_Melbourne.R at ",
        "the reference file above.")
