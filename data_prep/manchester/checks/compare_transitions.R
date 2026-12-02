###############################################################################
## data_prep/manchester/checks/compare_transitions.R
##
## Compares versions of the calibrated transition rates
## (health_transitions_manchester_<version>.csv, from transitions_calibration.R)
## as the EXPECTED NUMBER OF EVENTS in the model's own 2021 synthetic population:
## for each person, the rate for their LSOA21, sex and age, summed. That is
## roughly the deaths and new cases a year the microsimulation starts from, so
## common diseases and populated ages carry the weight they should (an
## unweighted mean over all LSOA x sex x age cells is dominated by ages 95-100,
## where almost nobody lives).
##
## Both columns are compared:
##   rate_raw  input rate before the PIF adjustment (what the microsimulation uses)
##   rate      rate_raw x (1 - PAF), the PIF-adjusted rate (what Java uses)
##
## Out (manchester/health/processed/comparison/):
##   expected_by_cause.csv      expected events by cause and version, with ratios
##   expected_by_age.csv        ... by cause x age group
##   expected_by_imd.csv        ... by cause x national IMD quintile
##   expected_by_sex.csv        ... by cause x sex
##   ratio_by_age.png, ratio_by_imd.png   newest / previous version, rate_raw
## and prints the cause table.
##
## Run from the project folder. Needs data.table and ggplot2. Each transitions file is ~460 MB; they are read one
## at a time, only the columns needed.
###############################################################################

suppressPackageStartupMessages({
  library(data.table); library(ggplot2); library(here)
})
source(here("config/run_config.R"))   # HEALTH_PROCESSED, RATES_FILE, rr_file(), read_pp_rr(), ZONES_FILE

# Versions to compare, oldest first (label = file name in manchester/health/processed).
# Dated copies saved by transitions_calibration.R are in processed/versions/:
# add them as e.g.  dec02 = "versions/health_transitions_manchester_261126_normalisation_latest_base_021226.csv"
# The current run's file (config/run_config.R) is overwritten each time
# transitions_calibration.R runs, so it is labelled with the date it was written.
current_label <- if (file.exists(RATES_FILE))
  paste0("current_", format(file.mtime(RATES_FILE), "%d%m%y")) else "current"
FILES <- c(
  aug07 = "health_transitions_manchester_07082026.csv",
  aug28 = "health_transitions_manchester_280826.csv",
  setNames(basename(RATES_FILE), current_label)
)
OUT <- file.path(HEALTH_PROCESSED, "comparison")
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

# ---- Population: the model's 2021 synthetic population, by LSOA21 x sex x age ----
message("Population: ", rr_file(REF_SCENARIO))
pop <- as.data.table(read_pp_rr(rr_file(REF_SCENARIO), cols = c("age", "gender", "zone")))
zones <- fread(ZONES_FILE, select = c("oaID", "lsoa21cd", "imd10"))
pop[zones, on = .(zone = oaID), `:=`(lsoa21cd = i.lsoa21cd, imd10 = i.imd10)]
n_people <- nrow(pop)
pop <- pop[!is.na(lsoa21cd),
           .(n = .N),
           by = .(lsoa21cd, sex = as.integer(gender), age = pmin(as.integer(age), 100L), imd10)]
message(format(sum(pop$n), big.mark = ","), " of ", format(n_people, big.mark = ","),
        " people placed in an LSOA21")

AGE_BREAKS <- c(0, 20, 40, 60, 70, 80, 90, Inf)
AGE_LABELS <- c("0-19", "20-39", "40-59", "60-69", "70-79", "80-89", "90+")

# ---- Expected events for one version ----
expected_for <- function(label, file) {
  path <- file.path(HEALTH_PROCESSED, file)
  if (!file.exists(path)) { warning("Not found, skipped: ", path, call. = FALSE); return(NULL) }
  message("Reading ", label, ": ", file)
  hdr  <- names(fread(path, nrows = 0L))
  want <- intersect(c("lsoa21cd", "sex", "age", "cause", "rate", "rate_raw"), hdr)
  r <- fread(path, select = want, showProgress = FALSE)
  if (!"rate" %in% names(r))     r[, rate := NA_real_]
  if (!"rate_raw" %in% names(r)) r[, rate_raw := NA_real_]
  r[, `:=`(sex = as.integer(sex), age = as.integer(age))]

  e <- r[pop, on = .(lsoa21cd, sex, age), nomatch = NULL, allow.cartesian = TRUE]
  rm(r); gc(verbose = FALSE)
  e[, `:=`(age_group = cut(age, AGE_BREAKS, labels = AGE_LABELS, right = FALSE),
           imd_quintile = as.integer(ceiling(imd10 / 2)),
           sex = fifelse(sex == 1L, "male", "female"))]
  # share of the population matched, from all-cause mortality (one row per person cell)
  matched <- e[cause == "all_cause_mortality", sum(n)] / sum(pop$n)
  message(sprintf("  %s: %.1f%% of the population matched a rate", label, 100 * matched))

  agg <- function(by) e[, .(rate = sum(n * rate), rate_raw = sum(n * rate_raw)), by = by][, version := label][]
  out <- list(cause = agg("cause"), age = agg(c("cause", "age_group")),
              imd = agg(c("cause", "imd_quintile")), sex = agg(c("cause", "sex")))
  rm(e); gc(verbose = FALSE)
  out
}

res <- Filter(Negate(is.null), Map(expected_for, names(FILES), FILES))
if (length(res) < 2) stop("Need at least two versions to compare.")
versions <- names(res)

# ---- Wide tables with ratios to the previous version ----
wide <- function(part, keys) {
  x <- rbindlist(lapply(res, `[[`, part))
  out <- dcast(x, as.formula(paste(paste(keys, collapse = " + "), "~ version")),
               value.var = c("rate_raw", "rate"))
  for (col in c("rate_raw", "rate")) for (i in seq_along(versions)[-1]) {
    a <- paste(col, versions[i - 1], sep = "_"); b <- paste(col, versions[i], sep = "_")
    out[, (paste0(col, "_ratio_", versions[i], "/", versions[i - 1])) := round(get(b) / get(a), 3)]
  }
  num <- names(out)[vapply(out, is.numeric, logical(1)) & !grepl("ratio|quintile", names(out))]
  out[, (num) := lapply(.SD, round, 1), .SDcols = num]
  setorderv(out, keys)[]
}
by_cause <- wide("cause", "cause")
by_age   <- wide("age", c("cause", "age_group"))
by_imd   <- wide("imd", c("cause", "imd_quintile"))
by_sex   <- wide("sex", c("cause", "sex"))

fwrite(by_cause, file.path(OUT, "expected_by_cause.csv"))
fwrite(by_age,   file.path(OUT, "expected_by_age.csv"))
fwrite(by_imd,   file.path(OUT, "expected_by_imd.csv"))
fwrite(by_sex,   file.path(OUT, "expected_by_sex.csv"))

message("\nExpected events a year in the 2021 synthetic population, by cause")
message("(rate_raw: input rates, used by the microsimulation; rate: PIF-adjusted, used by Java)")
print(by_cause[, c("cause", grep("^rate_raw_(?!ratio)", names(by_cause), value = TRUE, perl = TRUE),
                   grep("^rate_raw_ratio", names(by_cause), value = TRUE)), with = FALSE])
print(by_cause[, c("cause", grep("^rate_ratio", names(by_cause), value = TRUE)), with = FALSE])

# ---- Plots: newest / previous, rate_raw, by age group and IMD quintile ----
new <- versions[length(versions)]; old <- versions[length(versions) - 1]
plot_ratio <- function(dt, xvar, xlab, file) {
  d <- copy(dt)[, ratio := get(paste0("rate_raw_", new)) / get(paste0("rate_raw_", old))]
  d <- d[is.finite(ratio)]
  p <- ggplot(d, aes(x = factor(get(xvar)), y = ratio, group = 1)) +
    geom_hline(yintercept = 1, colour = "grey60") +
    geom_line(colour = "#2c7fb8") + geom_point(colour = "#2c7fb8", size = 1.5) +
    facet_wrap(~ cause, scales = "free_y", ncol = 4) +
    labs(x = xlab, y = paste0("Expected events, ", new, " / ", old),
         title = paste0("Input rates (rate_raw): ", new, " vs ", old),
         subtitle = "Expected events in the 2021 synthetic population; 1 = no change") +
    theme_minimal(base_size = 10) + theme(axis.text.x = element_text(angle = 45, hjust = 1))
  ggsave(file.path(OUT, file), p, width = 12, height = 10, dpi = 150, bg = "white")
}
plot_ratio(by_age, "age_group",    "Age group",                       "ratio_by_age.png")
plot_ratio(by_imd, "imd_quintile", "National IMD quintile (1 = most deprived)", "ratio_by_imd.png")
message("\nWritten to ", OUT)
