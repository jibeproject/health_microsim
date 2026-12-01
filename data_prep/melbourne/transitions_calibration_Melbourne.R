# ============================================================
# Melbourne transition-rate calibration
#
#   health_transitions_melbourne_raw.csv   (from health_data_Melbourne.Rmd)
#   pifs_<scenario>_<RUN_TAG>.csv          (from run_pif_calc_Melbourne.R)
#        |
#        |  1) apply PIF by age x sex x IRSD quintile, pooled fallback
#        |  2) post-process artefactual rate behaviour (A/B/C below)
#        |  3) translate to SILO/MITO format
#        v
#   health_transitions_melbourne_<RUN_TAG>.csv       (calibrated, SILO format)
#   health_transitions_melbourne_calibrated_raw.csv  (long, both rate columns)
#
# Adapted from data_prep/manchester/transitions_calibration.R (Manchester). What is gone:
# the whole LSOA11 <-> LSOA21 vintage reconciliation, the equal-split
# apportionment, lsoa21_universe and the changed-boundary checks. Melbourne is
# single-vintage SA2 2016 throughout, so location codes need no mapping.
#
# What is new: step 3. The SILO translation used to live at the end of
# health_data_Melbourne.Rmd, which meant the SILO file was built from
# UNCALIBRATED rates. It belongs after calibration, so it moved here.
# ============================================================

library(dplyr); library(tidyr); library(readr); library(stringr)
library(ggplot2); library(here)

# ---------------------------------------------------------------- paths ----
STUDY_REGION <- "melbourne"
RUN_TAG      <- "base20260819"

PATHS <- list(
  pifs      = here(STUDY_REGION, "preprocessing/health/processed",
                   paste0("pifs_base_", RUN_TAG, ".csv")),
  trans_raw = here(STUDY_REGION, "preprocessing/health/processed",
                   "health_transitions_melbourne_raw.csv"),
  irsd      = here(STUDY_REGION, "preprocessing/health/processed",
                   "sa2_irsd_deciles.rds"),
  out_dir   = here(STUDY_REGION, "preprocessing/health/processed"),
  plots     = here("images", "Melbourne", "calibration")
)

# Section 3 rewrites rates to remove artefacts (diabetes ramp, post-peak
# flattening). Leave FALSE on the first run: the diagnostic in section 3a
# reports where and how badly the rates actually misbehave, and the treatments
# should follow that evidence rather than be applied blind. Set TRUE once the
# diagnostic shows they are warranted.
APPLY_POST_PROCESSING <- FALSE

# Causes written to the SILO file. Must match keep_causes_silo in the Rmd.
KEEP_CAUSES_SILO <- c(
  "all_cause_mortality", "all_cause_dementia", "parkinson", "breast_cancer",
  "bladder_cancer", "colon_cancer", "endometrial_cancer", "esophageal_cancer",
  "gastric_cardia_cancer", "head_neck_cancer", "liver_cancer", "lung_cancer",
  "myeloid_leukemia", "rectum_cancer", "coronary_heart_disease", "stroke",
  "depression", "diabetes", "copd")

# -------------------------------------------------------------- helpers ----
clean_cause <- function(x) {
  x %>% str_replace_all("\u2019", "'") %>%
    str_replace_all("-", "_") %>%
    str_replace_all("parkinson's_disease", "parkinson") %>%
    str_replace_all("parkinsons_disease", "parkinson") %>%
    str_replace_all("head_and_neck_cancer", "head_neck_cancer")
}

sex_to_char <- function(x) case_when(
  x %in% c(1, "1", "M", "Male", "male")     ~ "male",
  x %in% c(2, "2", "F", "Female", "female") ~ "female",
  .default = as.character(x))

sex_to_num <- function(x) case_when(sex_to_char(x) == "male"   ~ 1L,
                                    sex_to_char(x) == "female" ~ 2L,
                                    .default = NA_integer_)

# pif_calc builds labels with sprintf("[%d,%d)"), so its top band is [95,100).
# Ages >= 100 are capped into it rather than falling into a [100,105) band
# that has no PIF.
PIF_MAX_AGE <- 99L

add_age_groups <- function(df) {
  df %>%
    mutate(age = as.integer(age),
           sex = sex_to_char(sex),
           .b  = pmin(age, PIF_MAX_AGE),
           age_group = sprintf("[%d,%d)", 5L * (.b %/% 5L), 5L * (.b %/% 5L + 1L)),
           age_group = if_else(is.na(age), NA_character_, age_group),
           sex_age_group = paste(sex, age_group, sep = "_")) %>%
    select(-.b)
}

safe_name <- function(x) str_replace_all(x, "[^A-Za-z0-9]+", "_")

# ============================================================
# 1) Read inputs
# ============================================================
pifs <- read_csv(PATHS$pifs, show_col_types = FALSE) %>%
  rename(cause = outcome) %>%
  mutate(cause = clean_cause(cause))

if (!"irsd_quintile" %in% names(pifs))
  stop("pifs CSV has no irsd_quintile column. Regenerate it with ",
       "run_pif_calc_Melbourne.R, which emits stratified rows (1..5) plus ",
       "pooled irsd_quintile = NA rows.")
if (anyDuplicated(pifs[, c("sex_age_group", "cause", "irsd_quintile")]))
  stop("pifs CSV has duplicate sex_age_group x cause x irsd_quintile keys; ",
       "the join below would multiply rows.")

# raw is long: age, sex, SA2_MAIN16, educ, cause, rate, measure.
# IMPORTANT: mortality `rate` is per 1,000; incidence rates are per person.
# Only the `measure` column distinguishes them, so every conversion below is
# keyed on it.
transition_raw <- read_csv(PATHS$trans_raw, show_col_types = FALSE) %>%
  mutate(cause = clean_cause(cause),
         sex   = sex_to_char(sex)) %>%
  add_age_groups()

irsd <- readRDS(PATHS$irsd) %>%
  transmute(SA2_MAIN16    = as.numeric(sa2_code),
            irsd_quintile = as.integer(irsd_quintile_nat))

message("raw: ", nrow(transition_raw), " rows, ",
        n_distinct(transition_raw$cause), " causes, ",
        n_distinct(transition_raw$SA2_MAIN16), " SA2s")

# ============================================================
# 2) Apply PIFs by age x sex x IRSD quintile, pooled fallback
# ============================================================
options(scipen = 999)

pifs_strat <- pifs %>%
  filter(!is.na(irsd_quintile)) %>%
  select(sex_age_group, cause, irsd_quintile,
         paf_strat = paf_combined_traditional)

pifs_pool <- pifs %>%
  filter(is.na(irsd_quintile)) %>%
  select(sex_age_group, cause, paf_pool = paf_combined_traditional)

# If the CSV carries no pooled rows, rebuild them exactly from the stratified
# components: combined PAF = 1 - total_pop / sum_rr_individual, so pooling
# across quintiles means summing both components then taking the ratio.
if (nrow(pifs_pool) == 0) {
  message("No pooled rows in pifs CSV; reconstructing from stratified components.")
  stopifnot(all(c("total_pop", "sum_rr_individual") %in% names(pifs)))
  pifs_pool <- pifs %>%
    filter(!is.na(irsd_quintile)) %>%
    group_by(sex_age_group, cause) %>%
    summarise(total_pop = sum(total_pop, na.rm = TRUE),
              sum_rr_individual = sum(sum_rr_individual, na.rm = TRUE),
              .groups = "drop") %>%
    mutate(paf_pool = if_else(sum_rr_individual > 0,
                              1 - total_pop / sum_rr_individual, 0)) %>%
    select(sex_age_group, cause, paf_pool)
}

pif_vals <- c(pifs_strat$paf_strat, pifs_pool$paf_pool)
if (all(is.na(pif_vals)) || isTRUE(max(abs(pif_vals), na.rm = TRUE) < 1e-12))
  stop("All PIFs are NA or zero, so rate would equal rate_raw. ",
       "Check pif_calc_Melbourne.R and regenerate the CSV.")

transition_data <- transition_raw %>%
  rename(rate_raw = rate) %>%
  left_join(irsd,       by = "SA2_MAIN16") %>%
  left_join(pifs_strat, by = c("cause", "sex_age_group", "irsd_quintile")) %>%
  left_join(pifs_pool,  by = c("cause", "sex_age_group")) %>%
  mutate(
    paf = coalesce(paf_strat, paf_pool, 0),
    paf = if_else(age < 20, 0, paf),
    pif_source = case_when(age < 20          ~ "none_age<20",
                           !is.na(paf_strat) ~ "irsd_stratified",
                           !is.na(paf_pool)  ~ "pooled_fallback",
                           .default          = "missing_zeroed"),
    rate = rate_raw * (1 - paf))

message("PIF source breakdown:")
print(count(transition_data, pif_source, sort = TRUE))

# "missing_zeroed" can only be a key mismatch (cause / sex_age_group /
# quintile), not sparse data - the pooled table covers every sex_age_group x
# cause. In Manchester this silently hit ~100% of mortality rows because
# sex_age_group read "M_[40,45)" instead of "male_[40,45)".
zeroed <- filter(transition_data, pif_source == "missing_zeroed")
if (nrow(zeroed))
  warning(nrow(zeroed), " row(s) (",
          round(100 * nrow(zeroed) / nrow(transition_data), 2),
          "%) matched no PIF and were zeroed. Unmatched keys, e.g.:\n",
          paste(capture.output(print(distinct(zeroed, cause, sex, irsd_quintile) %>%
                                       head(10))), collapse = "\n"))

n_no_q <- sum(is.na(transition_data$irsd_quintile))
if (n_no_q)
  warning(n_no_q, " row(s) have no IRSD quintile and used the pooled PIF. ",
          "Check SA2_MAIN16 matches between the IRSD lookup and the raw file.")

changed <- sum(abs(transition_data$rate - transition_data$rate_raw) > 1e-12,
               na.rm = TRUE)
message("PIF changed ", changed, " of ", nrow(transition_data), " rows (",
        round(100 * changed / nrow(transition_data), 2), "%)")
if (changed == 0L)
  warning("PIF changed 0 rows. Check that cause / sex_age_group / ",
          "irsd_quintile keys match between pifs and the raw file.")

stopifnot(sum(is.na(transition_data$rate)) == 0)

# ============================================================
# 3a) DIAGNOSTIC: do the rates actually misbehave?
#
# Runs always. Two things the Manchester treatments assume:
#   - diseases expected to rise with age instead decline after a peak, which
#     would be sparse-count artefact at old ages
#   - diabetes has a spurious juvenile spike then a near-zero trough before
#     the real Type-2 rise
# The numbers below say whether either is present in Melbourne, and how big.
# Decide from these before setting APPLY_POST_PROCESSING.
# ============================================================
mel_shape <- transition_data %>%
  group_by(cause, sex, age) %>%
  summarise(rate = mean(rate), .groups = "drop") %>%
  arrange(cause, sex, age)

peak_report <- mel_shape %>%
  group_by(cause, sex) %>%
  summarise(peak_age    = age[which.max(rate)],
            peak_rate   = max(rate),
            end_rate    = rate[which.max(age)],
            drop_pct    = round(100 * (1 - rate[which.max(age)] / max(rate)), 1),
            ages_after  = sum(age > age[which.max(rate)]),
            .groups     = "drop") %>%
  arrange(desc(drop_pct))

message("\nPost-peak decline (large drop_pct on a disease expected to rise ",
        "with age is the artefact the peak-flatten treatment targets):")
print(as.data.frame(peak_report), row.names = FALSE)

# Diabetes shape below 40: is there a juvenile hump and a trough?
dia <- mel_shape %>% filter(cause == "diabetes", age <= 45)
if (nrow(dia)) {
  message("\nDiabetes rate by age (mean across SA2s), ages 10-45:")
  dia %>% filter(age >= 10) %>%
    tidyr::pivot_wider(names_from = sex, values_from = rate) %>%
    mutate(across(where(is.numeric), ~ signif(.x, 3))) %>%
    as.data.frame() %>% print(row.names = FALSE)
}

# ============================================================
# 3) Post-processing: artefactual rate behaviour
#
# A - DIABETES: NDA-calibrated linear ramp below age 40; ages >= 40 untouched.
# B - PEAK-FLATTEN: diseases expected to rise monotonically with age. Any
#     decline after the peak is sparse-count artefact, so hold at the peak.
# C - NO FIX: all_cause_mortality (real exponential rise) and depression
#     (genuinely peaks in young adults, so flattening would be wrong).
#
# Applied to rate and rate_raw independently, per (SA2, sex, educ, cause).
# ============================================================
PEAK_FLATTEN_CAUSES <- c(
  "all_cause_dementia", "bladder_cancer", "breast_cancer", "colon_cancer",
  "copd", "coronary_heart_disease", "endometrial_cancer", "esophageal_cancer",
  "gastric_cardia_cancer", "head_neck_cancer", "liver_cancer", "lung_cancer",
  "myeloid_leukemia", "parkinson", "rectum_cancer", "stroke")
NO_FIX_CAUSES <- c("all_cause_mortality", "depression")

# NHS England National Diabetes Audit 2025-26, "Type 2 and other
# registrations", England. Age distribution of registered patients:
#   <40 4.4% (40 yrs -> 0.110%/yr) | 40-64 43.0% (25 yrs -> 1.720%/yr)
# NDA_RAMP_RATIO is the age-39 rate as a fraction of the GBD rate at 40:
#   2 * (0.110 / 1.720) = 0.128. The factor of 2 is because a linear ramp has
#   mean = endpoint/2, and the NDA pct/yr ratio gives the band mean.
# NOTE: this constant is English. If an Australian equivalent (AIHW diabetes
# prevalence by age) is available, substitute it.
NDA_RAMP_RATIO <- 2 * (4.4 / 40) / (43.0 / 25)

# GBD diabetes has a spurious juvenile spike at ~15-25 and the real Type-2
# peak at ~50-65, with a near-zero trough between. Anchoring a ramp at that
# trough flattens everything below 40, so anchor at the age-40 value instead.
fix_diabetes_nda <- function(vals, ages) {
  if (all(is.na(vals)) || length(vals) < 2) return(vals)
  i40 <- which(ages >= 40)
  if (!length(i40)) return(vals)
  target39 <- NDA_RAMP_RATIO * vals[i40[1]]
  pre <- which(ages < 40)
  if (!length(pre)) return(vals)
  span <- 39 - ages[1]
  vals[pre] <- if (span > 0) target39 * (ages[pre] - ages[1]) / span else target39
  vals
}

fix_peak_flatten <- function(vals) {
  if (all(is.na(vals))) return(vals)
  pk <- which.max(vals)
  if (pk < length(vals)) vals[(pk + 1L):length(vals)] <- vals[pk]
  vals
}

unaccounted <- setdiff(unique(transition_data$cause),
                       c("diabetes", PEAK_FLATTEN_CAUSES, NO_FIX_CAUSES))
if (length(unaccounted))
  warning("Causes with no treatment assigned (they receive no fix): ",
          paste(unaccounted, collapse = ", "))

if (APPLY_POST_PROCESSING) {
  message("Applying post-processing fixes ...")
  transition_data <- transition_data %>%
    group_by(SA2_MAIN16, sex, educ, cause) %>%
    group_modify(~ {
      df <- arrange(.x, age)
      if (.y$cause == "diabetes") {
        df$rate     <- fix_diabetes_nda(df$rate,     df$age)
        df$rate_raw <- fix_diabetes_nda(df$rate_raw, df$age)
      } else if (.y$cause %in% PEAK_FLATTEN_CAUSES) {
        df$rate     <- fix_peak_flatten(df$rate)
        df$rate_raw <- fix_peak_flatten(df$rate_raw)
      }
      df
    }) %>%
    ungroup()
} else {
  message("APPLY_POST_PROCESSING is FALSE: rates are passed through unchanged. ",
          "Review the diagnostic above before enabling.")
}

dir.create(PATHS$out_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(transition_data %>%
            select(age, sex, SA2_MAIN16, educ, cause, measure,
                   rate, rate_raw, irsd_quintile, pif_source),
          file.path(PATHS$out_dir,
                    "health_transitions_melbourne_calibrated_raw.csv"))

# ============================================================
# 4) Translate to SILO/MITO format
#
# Moved here from health_data_Melbourne.Rmd, which built the SILO file from
# UNCALIBRATED rates. Four steps:
#   a) rate -> prob. Mortality rate is PER 1,000, incidence is per person.
#   b) extend causes that stop at 95 or 99 out to age 100
#   c) fill the 4 unpopulated SA2s (West Melbourne, Port Melbourne Industrial,
#      Moorabbin Airport, Essendon Airport) with the median across SA2s
#   d) numeric sex/educ coding and Diseases.java cause names
# ============================================================

# (a) rate -> probability
silo <- transition_data %>%
  mutate(rate_person = if_else(measure == "deaths", rate / 1000, rate),
         prob = 1 - exp(-rate_person)) %>%
  select(SA2_MAIN16, age, sex, educ, cause, prob)

stopifnot(all(silo$prob >= 0), all(silo$prob <= 1))

# (b) extend to age 100 where a cause stops earlier
top_age <- silo %>% group_by(cause) %>% summarise(mx = max(age), .groups = "drop")
ext <- silo %>%
  inner_join(filter(top_age, mx < 100), by = "cause") %>%
  filter(age == mx) %>%
  select(-mx) %>%
  rowwise() %>%
  mutate(age = list((age + 1):100)) %>%
  unnest(age) %>%
  ungroup()
silo <- bind_rows(silo, ext)
message("extended ", nrow(ext), " rows to age 100")

# (c) fill unpopulated SA2s with the median across SA2s
all_sa2  <- sort(unique(irsd$SA2_MAIN16))
have_sa2 <- silo %>% group_by(cause) %>% summarise(n = n_distinct(SA2_MAIN16),
                                                   .groups = "drop")
fill <- silo %>%
  group_by(cause) %>%
  group_modify(~ {
    miss <- setdiff(all_sa2, unique(.x$SA2_MAIN16))
    if (!length(miss)) return(.x[0, ])
    .x %>% group_by(age, sex, educ) %>%
      summarise(prob = median(prob, na.rm = TRUE), .groups = "drop") %>%
      rowwise() %>% mutate(SA2_MAIN16 = list(miss)) %>%
      unnest(SA2_MAIN16) %>% ungroup()
  }) %>%
  ungroup()
silo <- bind_rows(silo, fill)
message("filled ", nrow(fill), " rows for SA2s with no disaggregated value")

# (d) SILO coding and cause names (see Diseases.java)
silo <- silo %>%
  mutate(sex  = sex_to_num(sex),
         educ = case_when(educ == "low" ~ 1L, educ == "medium" ~ 2L,
                          educ == "high" ~ 3L, .default = NA_integer_),
         cause = case_when(cause == "all_cancers" ~ "all_cause_cancer",
                           .default = cause)) %>%
  filter(cause %in% KEEP_CAUSES_SILO) %>%
  select(SA2_MAIN16, age, sex, educ, cause, prob) %>%
  arrange(cause, SA2_MAIN16, sex, age)

silo_path <- file.path(PATHS$out_dir,
                       paste0("health_transitions_melbourne_", RUN_TAG, ".csv"))
write_csv(silo, silo_path)
message("wrote ", nrow(silo), " rows to ", silo_path)

# ============================================================
# 5) Checks
# ============================================================
CHK <- new.env(); CHK$fail <- character(0)
chk <- function(cond, msg) {
  if (!isTRUE(cond)) CHK$fail <- c(CHK$fail, msg)
  invisible(cond)
}

n_sa2 <- n_distinct(irsd$SA2_MAIN16)
chk(n_distinct(silo$SA2_MAIN16) == n_sa2,
    sprintf("all %d SA2s present (got %d)", n_sa2, n_distinct(silo$SA2_MAIN16)))
chk(all(KEEP_CAUSES_SILO %in% silo$cause),
    paste("missing causes:", paste(setdiff(KEEP_CAUSES_SILO, silo$cause),
                                   collapse = ", ")))
chk(!anyNA(silo$prob), "no NA probabilities")
chk(all(silo$prob >= 0 & silo$prob <= 1), "probabilities within [0,1]")
chk(all(silo$sex %in% c(1L, 2L)), "sex coded 1/2")
chk(all(range(silo$age) == c(0, 100)), "ages span 0-100")
chk(all(is.na(silo$educ[silo$cause != "all_cause_mortality"])),
    "educ is NA for every non-mortality cause")
chk(all(!is.na(silo$educ[silo$cause == "all_cause_mortality"])),
    "educ is set for every mortality row")
chk(nrow(filter(silo, cause == "all_cause_mortality")) == n_sa2 * 101 * 2 * 3,
    "mortality is complete: SA2 x 101 ages x 2 sexes x 3 education levels")
chk(!anyDuplicated(silo[, c("SA2_MAIN16", "age", "sex", "educ", "cause")]),
    "no duplicate keys")

cat("\n============ CHECKS ============\n")
if (!length(CHK$fail)) cat("All checks passed.\n") else
  cat(length(CHK$fail), "failed:\n", paste0("  - ", CHK$fail, collapse = "\n"), "\n")

# ============================================================
# 6) Plots: calibrated vs raw, one PNG per cause
# ============================================================
dir.create(PATHS$plots, recursive = TRUE, showWarnings = FALSE)

plot_dat <- transition_data %>%
  group_by(cause, sex, age) %>%
  summarise(`Rate (calibrated)` = mean(rate),
            `Rate (raw)`        = mean(rate_raw), .groups = "drop") %>%
  pivot_longer(starts_with("Rate"), names_to = "series", values_to = "value")

for (cz in unique(plot_dat$cause)) {
  p <- plot_dat %>% filter(cause == cz) %>%
    ggplot(aes(age, value, colour = series)) +
    geom_line(linewidth = 0.8) +
    facet_wrap(~ sex) +
    labs(title = cz, subtitle = paste("Melbourne mean across SA2s -", RUN_TAG),
         x = "Age", y = "Rate", colour = NULL) +
    theme_bw() + theme(legend.position = "bottom")
  ggsave(file.path(PATHS$plots, paste0(safe_name(cz), ".png")), p,
         width = 9, height = 4.5, dpi = 150)
}
message("plots -> ", PATHS$plots)
