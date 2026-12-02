###############################################################################
## data_prep/manchester/checks/plot_flattening.R
##
## Shows what the peak-flattening in transitions_calibration.R (section 6,
## APPLY_PEAK_FLATTEN) does to the rates, by comparing a calibrated transitions
## file made with it and one made without it:
##   - Greater Manchester average rate by age (50-100), weighted by the 2021
##     synthetic population, by sex                    -> flattening_gm_average.png
##   - the same for two example LSOAs: one in national IMD decile 1 (most
##     deprived) and one in decile 10                  -> flattening_example_lsoas.png
##   - expected cases a year at ages 80+, 85+ and 90+ in the synthetic
##     population, both versions                       -> flattening_expected_old_ages.csv
## for the causes the flattening can change (diabetes and PEAK_FLATTEN_CAUSES).
## The rate shown is rate_raw (the input rate, before the PIF adjustment).
##
## Before running: keep a copy of a file made WITH flattening (e.g. rename the
## dated copy in processed/versions/ to end in _flattened.csv), then run
## transitions_calibration.R with APPLY_PEAK_FLATTEN <- FALSE, and set the two
## file names below. Outputs go to manchester/health/processed/comparison/.
###############################################################################

suppressPackageStartupMessages({
  library(data.table); library(ggplot2); library(here)
})
source(here("config/run_config.R"))   # HEALTH_PROCESSED, RATES_FILE, RR_TAG, rr_file(), read_pp_rr(), ZONES_FILE

# The two versions (paths relative to manchester/health/processed)
FILE_FLAT   <- file.path("versions", paste0("health_transitions_manchester_", RR_TAG, "_021226_flattened.csv"))
FILE_NOFLAT <- basename(RATES_FILE)   # the current file, made with APPLY_PEAK_FLATTEN <- FALSE

CAUSES <- c("diabetes", "myeloid_leukemia", "myeloma", "lung_cancer", "colon_cancer",
            "copd", "breast_cancer", "bladder_cancer", "head_neck_cancer")
OUT <- file.path(HEALTH_PROCESSED, "comparison")
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

read_version <- function(file, label) {
  path <- file.path(HEALTH_PROCESSED, file)
  if (!file.exists(path)) stop("Not found: ", path, call. = FALSE)
  message("Reading ", label, ": ", file)
  r <- fread(path, select = c("lsoa21cd", "sex", "age", "cause", "rate_raw"), showProgress = FALSE)
  r <- r[cause %in% CAUSES]
  r[, `:=`(sex = fifelse(as.integer(sex) == 1L, "male", "female"), age = as.integer(age), version = label)]
  r
}
rates <- rbind(read_version(FILE_FLAT, "with flattening"),
               read_version(FILE_NOFLAT, "without flattening"))
rates[, version := factor(version, levels = c("without flattening", "with flattening"))]

# Population: the 2021 synthetic population by LSOA21 x sex x age
pop <- as.data.table(read_pp_rr(rr_file(REF_SCENARIO), cols = c("age", "gender", "zone")))
zones <- fread(ZONES_FILE, select = c("oaID", "lsoa21cd", "imd10"))
pop[zones, on = .(zone = oaID), `:=`(lsoa21cd = i.lsoa21cd, imd10 = i.imd10)]
pop <- pop[!is.na(lsoa21cd), .(n = .N),
           by = .(lsoa21cd, sex = fifelse(as.integer(gender) == 1L, "male", "female"),
                  age = pmin(as.integer(age), 100L))]

# ---- 1. Greater Manchester average by age, population-weighted ----
# Weights: each LSOA's population at that age and sex (the same weights in
# both versions), so the curve shows the rate a typical person of that age has.
w <- pop[, .(lsoa21cd, sex, age, n)]
gm <- rates[w, on = .(lsoa21cd, sex, age), nomatch = NULL][
  , .(rate = sum(n * rate_raw) / sum(n)), by = .(version, cause, sex, age)]
p1 <- ggplot(gm[age >= 50], aes(age, rate * 1e5, colour = version, linetype = version)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ cause + sex, scales = "free_y", ncol = 4) +
  scale_colour_manual(values = c("without flattening" = "#2c7fb8", "with flattening" = "#d95f0e")) +
  labs(x = "Age", y = "Incidence per 100,000 a year (rate_raw)", colour = NULL, linetype = NULL,
       title = "Greater Manchester average rate by age, with and without the peak-flattening",
       subtitle = "Population-weighted over LSOAs (2021 synthetic population)") +
  theme_minimal(base_size = 9) + theme(legend.position = "top")
ggsave(file.path(OUT, "flattening_gm_average.png"), p1, width = 12, height = 14, dpi = 150, bg = "white")

# ---- 2. Two example LSOAs: most and least deprived national IMD decile ----
lsoa_pop <- pop[, .(n = sum(n)), by = lsoa21cd][zones[, .(imd10 = first(imd10)), by = lsoa21cd], on = "lsoa21cd"]
example <- c(lsoa_pop[imd10 == 1][order(-n)][1, lsoa21cd], lsoa_pop[imd10 == 10][order(-n)][1, lsoa21cd])
lab <- setNames(c(paste0(example[1], " (IMD decile 1)"), paste0(example[2], " (IMD decile 10)")), example)
ex <- rates[lsoa21cd %in% example & age >= 50 & cause %in% c("diabetes", "myeloid_leukemia", "breast_cancer", "lung_cancer")]
ex[, lsoa := lab[lsoa21cd]]
p2 <- ggplot(ex, aes(age, rate_raw * 1e5, colour = version, linetype = version)) +
  geom_line(linewidth = 0.8) +
  facet_grid(cause ~ lsoa + sex, scales = "free_y") +
  scale_colour_manual(values = c("without flattening" = "#2c7fb8", "with flattening" = "#d95f0e")) +
  labs(x = "Age", y = "Incidence per 100,000 a year (rate_raw)", colour = NULL, linetype = NULL,
       title = "Two example LSOAs, with and without the peak-flattening") +
  theme_minimal(base_size = 9) + theme(legend.position = "top")
ggsave(file.path(OUT, "flattening_example_lsoas.png"), p2, width = 12, height = 9, dpi = 150, bg = "white")

# ---- 3. Expected cases a year at the oldest ages ----
e <- rates[pop, on = .(lsoa21cd, sex, age), nomatch = NULL]
old <- rbindlist(lapply(c(80L, 85L, 90L), function(a)
  e[age >= a, .(cases = sum(n * rate_raw)), by = .(cause, version)][, ages := paste0(a, "+")]))
old_w <- dcast(old, cause + ages ~ version, value.var = "cases")
setnames(old_w, c("without flattening", "with flattening"), c("without", "with"))
old_w[, `:=`(without = round(without, 1), with = round(with, 1),
             pct_more_with_flattening = round(100 * (with / without - 1), 1))]
setorder(old_w, cause, ages)
fwrite(old_w, file.path(OUT, "flattening_expected_old_ages.csv"))
message("\nExpected cases a year in the 2021 synthetic population, with and without flattening:")
print(old_w)
message("\nWritten to ", OUT, ": flattening_gm_average.png, flattening_example_lsoas.png, ",
        "flattening_expected_old_ages.csv")
