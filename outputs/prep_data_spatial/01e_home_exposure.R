# =============================================================================
# STAGE 1e — Home-based exposures (reference only), per LSOA and per LAD
#
# Reads the person-level home-based exposure file (exposure at the home
# location, reference scenario only) and computes the same statistics as the
# total exposures in 01_preprocess_medians.R (LSOA) and 01d_lad_metrics.R (LAD):
#   - percentile metrics: p05, p25, p50, p75 (+ mean at LAD level)
#   - mean-only metrics (noise HA, HSD): mean
# Only metrics that exist as columns in the home file are summarised; mMETs is
# not an exposure, so it is left out.
#
# Produces:  outputs/app/maps/home_exposure_by_lsoa.rds  (long: lsoa21cd, metric, stat, value)
#            outputs/app/maps/home_exposure_by_lad.rds   (long: ladcd, ladnm, metric, stat, value)
# =============================================================================

pkgs <- c("duckdb", "DBI", "dplyr", "readr", "tidyr")
to_install <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(to_install)) install.packages(to_install)
invisible(lapply(pkgs, library, character.only = TRUE))

source(here::here("outputs/prep_data_spatial/00_paths.R"))   # home_path, zone_path
check_inputs(c(home_path, zone_path))

# same metric lists as 01_preprocess_medians.R / 01d_lad_metrics.R (minus mmets)
pctile_metrics <- c(
  "exposure_normalised_pm25",
  "exposure_normalised_no2",
  "exposure_normalised_noise_Lden",
  "exposure_normalised_ndvi"
)
mean_metrics <- c("exposure_noise_HA", "exposure_noise_HSD")

duckdb_tmp <- file.path(tempdir(), "duckdb_tmp")
dir.create(duckdb_tmp, showWarnings = FALSE, recursive = TRUE)
con <- dbConnect(duckdb::duckdb(
  config = list(temp_directory = normalizePath(duckdb_tmp, winslash = "/"))
))

# ---- which metrics does the home file actually have? ------------------------
home_cols <- dbGetQuery(con, sprintf(
  "DESCRIBE SELECT * FROM read_csv_auto('%s', header=true)", home_path))$column_name
if (!"zone" %in% home_cols) {
  stop("No 'zone' column in ", home_path, ". Columns found:\n  ",
       paste(home_cols, collapse = ", "), call. = FALSE)
}
pctile_metrics <- intersect(pctile_metrics, home_cols)
mean_metrics   <- intersect(mean_metrics, home_cols)
if (!length(c(pctile_metrics, mean_metrics))) {
  stop("None of the expected exposure columns are in ", home_path,
       ". Columns found:\n  ", paste(home_cols, collapse = ", "), call. = FALSE)
}
message("Home-based metrics found: ",
        paste(c(pctile_metrics, mean_metrics), collapse = ", "))

# ---- aggregation SQL (same statistics as the total exposures) ---------------
pctile_exprs <- unlist(lapply(pctile_metrics, function(m) c(
  sprintf("quantile_cont(e.%s, 0.05) AS %s__p05", m, m),
  sprintf("quantile_cont(e.%s, 0.25) AS %s__p25", m, m),
  sprintf("quantile_cont(e.%s, 0.50) AS %s__p50", m, m),
  sprintf("quantile_cont(e.%s, 0.75) AS %s__p75", m, m),
  sprintf("avg(e.%s) AS %s__mean", m, m)
)))
mean_exprs <- vapply(mean_metrics, function(m)
  sprintf("avg(e.%s) AS %s__mean", m, m), character(1))
agg_sql <- paste(c(pctile_exprs, mean_exprs), collapse = ",\n  ")

zones_lkp <- readr::read_csv(zone_path, show_col_types = FALSE) |>
  dplyr::select(oaID, lsoa21cd, ladcd, ladnm) |>
  dplyr::distinct()
duckdb::duckdb_register(con, "zones_lkp", zones_lkp)

summarise_by <- function(keys) {
  key_sql <- paste0("z.", keys, collapse = ", ")
  dbGetQuery(con, sprintf("
    SELECT %s, count(*) AS n_people,
           %s
    FROM read_csv_auto('%s', header=true, sample_size=-1) e
    JOIN zones_lkp z ON e.zone = z.oaID
    GROUP BY %s",
    key_sql, agg_sql, home_path, key_sql))
}

to_long <- function(wide, keys) {
  wide |>
    tidyr::pivot_longer(-dplyr::all_of(c(keys, "n_people")),
                        names_to  = c("metric", "stat"),
                        names_sep = "__",
                        values_to = "value")
}

message("Summarising home-based exposures by LSOA ...")
lsoa_wide <- summarise_by("lsoa21cd")
message("Summarising home-based exposures by LAD ...")
lad_wide  <- summarise_by(c("ladcd", "ladnm"))

dbDisconnect(con, shutdown = TRUE)

if (!dir.exists("outputs/app/maps")) dir.create("outputs/app/maps")
saveRDS(to_long(lsoa_wide, "lsoa21cd"), "outputs/app/maps/home_exposure_by_lsoa.rds")
saveRDS(to_long(lad_wide, c("ladcd", "ladnm")), "outputs/app/maps/home_exposure_by_lad.rds")
message("Saved outputs/app/maps/home_exposure_by_lsoa.rds (", nrow(lsoa_wide), " LSOAs)")
message("Saved outputs/app/maps/home_exposure_by_lad.rds (", nrow(lad_wide), " LADs)")
