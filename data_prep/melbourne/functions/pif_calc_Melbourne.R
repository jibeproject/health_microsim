### PIF calculation for Melbourne
###
### Adapted from functions/pif_calc.R (Manchester). Differences:
###   geography  zone is SA1_7DIGITCODE_2016; the first five characters are
###              the SA2 5-digit code, so no zoneSystem.csv is needed. The
###              5->9 digit step uses the ABS geography file.
###   deprivation  irsd_quintile (1..5, NATIONAL IRSD) replaces imd_decile
###              (1..10). This is the grouping the AIHW relative risks and the
###              Cancer Atlas SIRs are defined on.
###   prevalence  the Melbourne prevalence file stores `prob`, not `rate`, so
###              the `prob = 1 - exp(-rate)` step is NOT applied here. See the
###              PREVALENCE_IS_LOGIT note below.
###   causes     `parkinson` (Manchester uses `parkinson's_disease`)
###
### The PIF arithmetic is unchanged from the Manchester version.

library(dplyr); library(tidyr); library(readr); library(tibble)
library(data.table); library(here); library(stringr)

# The Rmd applies prob = 1 - exp(-rate) to prevalence, which is the
# incidence-rate-to-probability formula and wrong for a proportion (it shrinks
# 0.29 to 0.25). TRUE inverts it with -log(1 - prob). Set FALSE once the Rmd
# stops transforming prevalence, or this double-corrects.
FIX_PREVALENCE_PROB <- TRUE

calculate_pif_melbourne <- function(synth_pop,
                                    study_region = "melbourne") {

  # ---------------------------------------------------------------
  # 1. Geography: zone -> SA2
  # ---------------------------------------------------------------
  sa2_geo <- read_csv(
    here(study_region, "preprocessing/health/original/ABS/SA2_2016_AUST.csv"),
    col_types = cols(.default = col_character())) %>%
    filter(GCCSA_NAME_2016 == "Greater Melbourne") %>%
    transmute(sa2_5dig   = SA2_5DIGITCODE_2016,
              SA2_MAIN16 = as.numeric(SA2_MAINCODE_2016))

  irsd <- readRDS(here(study_region,
                       "preprocessing/health/processed/sa2_irsd_deciles.rds")) %>%
    transmute(SA2_MAIN16    = as.numeric(sa2_code),
              irsd_quintile = as.integer(irsd_quintile_nat))

  # ---------------------------------------------------------------
  # 2. Prevalence
  # ---------------------------------------------------------------
  prevalence <- read_csv(
    here(study_region,
         "preprocessing/health/processed/health_transitions_melbourne_prevalence_SA2.csv"),
    show_col_types = FALSE)

  if (FIX_PREVALENCE_PROB) {
    if (max(prevalence$prob) > 0.60)
      stop("max prob = ", round(max(prevalence$prob), 3),
           " - already corrected. Set FIX_PREVALENCE_PROB <- FALSE.")
    prevalence <- mutate(prevalence, prob = -log(1 - prob))
  }

  prevalence <- prevalence %>%
    mutate(sex   = if_else(sex == 1, "male", "female"),
           cause = str_replace_all(cause, "\u2019", "'"),
           cause = str_replace_all(cause, "head_and_neck_cancer",
                                   "head_neck_cancer"))

  # ---------------------------------------------------------------
  # 3. Attach geography + prevalence to the synthetic population
  # ---------------------------------------------------------------
  synth_pop_wprob <- synth_pop %>%
    rename(sex = gender) %>%
    mutate(sex      = if_else(sex == 1, "male", "female"),
           sa2_5dig = substr(as.character(zone), 1, 5)) %>%
    left_join(sa2_geo, by = "sa2_5dig") %>%
    left_join(irsd,    by = "SA2_MAIN16") %>%
    select(id, age, sex, SA2_MAIN16, irsd_quintile, starts_with("rr")) %>%
    left_join(
      prevalence %>%
        pivot_wider(id_cols = c(age, sex, SA2_MAIN16),
                    names_from = cause, values_from = prob),
      by = c("age", "sex", "SA2_MAIN16"))

  # An unmatched zone would silently drop the person from the stratified table
  n_bad <- sum(is.na(synth_pop_wprob$SA2_MAIN16))
  if (n_bad) warning(n_bad, " people have an unmatched zone", call. = FALSE)

  # ---------------------------------------------------------------
  # 4. Allocate disease statuses
  # ---------------------------------------------------------------
  set.seed(123)

  # Excludes all_cause_mortality (not a disease state). diabetes IS included -
  # it drives the diabetes-conditional CHD/stroke RR below.
  disease_vars_all <- c(
    "copd", "all_cause_dementia", "bladder_cancer", "breast_cancer",
    "colon_cancer", "coronary_heart_disease", "depression", "diabetes",
    "endometrial_cancer", "esophageal_cancer", "gastric_cardia_cancer",
    "head_neck_cancer", "liver_cancer", "lung_cancer", "myeloid_leukemia",
    "parkinson", "rectum_cancer", "stroke")

  dv <- intersect(disease_vars_all, names(synth_pop_wprob))
  if (length(setdiff(disease_vars_all, dv)))
    warning("Absent from prevalence: ",
            paste(setdiff(disease_vars_all, dv), collapse = ", "), call. = FALSE)

  synth_pop_prev <- synth_pop_wprob %>%
    mutate(across(all_of(dv), ~ ifelse(runif(n()) < coalesce(.x, 0), 1L, 0L),
                  .names = "{.col}_status")) %>%
    select(id, age, sex, SA2_MAIN16, irsd_quintile,
           ends_with("_status"), starts_with("RR")) %>%
    mutate(endometrial_cancer_status =
             if_else(sex == "male", 0L, endometrial_cancer_status),
           breast_cancer_status =
             if_else(sex == "male", 0L, breast_cancer_status))

  sample <- synth_pop_prev

  # ---------------------------------------------------------------
  # 5. Multi-disease RR -> all_cause_mortality
  #    1 disease 1.23 | 2 1.62 | 3 2.09 | 4 2.77 | 5 3.46 | 6+ 5.14
  # ---------------------------------------------------------------
  disease_rr_lookup <- sample %>%
    select(id, age, sex, ends_with("_status")) %>%
    mutate(n_diseases = rowSums(across(ends_with("_status")), na.rm = TRUE),
           `rr_disease^all_cause_mortality` = case_when(
             n_diseases == 0 ~ 1.00, n_diseases == 1 ~ 1.23,
             n_diseases == 2 ~ 1.62, n_diseases == 3 ~ 2.09,
             n_diseases == 4 ~ 2.77, n_diseases == 5 ~ 3.46,
             n_diseases >= 6 ~ 5.14)) %>%
    select(id, age, sex, `rr_disease^all_cause_mortality`)

  # ---------------------------------------------------------------
  # 5b. Diabetes-conditional RR for CHD and stroke
  #     CHD male 2.16 / female 2.82; stroke male 1.83 / female 2.28
  # ---------------------------------------------------------------
  diabetes_rr_lookup <- sample %>%
    select(id, age, sex, diabetes_status) %>%
    mutate(`rr_diabetes^coronary_heart_disease` = case_when(
             is.na(diabetes_status) | diabetes_status == 0 ~ 1.00,
             diabetes_status == 1 & sex == "male"          ~ 2.16,
             diabetes_status == 1 & sex == "female"        ~ 2.82),
           `rr_diabetes^stroke` = case_when(
             is.na(diabetes_status) | diabetes_status == 0 ~ 1.00,
             diabetes_status == 1 & sex == "male"          ~ 1.83,
             diabetes_status == 1 & sex == "female"        ~ 2.28)) %>%
    select(id, age, sex, `rr_diabetes^coronary_heart_disease`,
           `rr_diabetes^stroke`)

  # ---------------------------------------------------------------
  # 6. Exposure RR columns
  # ---------------------------------------------------------------
  sample <- sample %>% select(id, age, sex, irsd_quintile, starts_with("RR"))
  colnames(sample) <- gsub("-", "_", tolower(colnames(sample)))

  keywords <- c("air_pollution_no2", "air_pollution_pm25",
                "physical_activity", "noise", "ndvi")
  pattern  <- paste0("(", paste0(keywords, collapse = "|"), ")_(.*)")
  colnames(sample) <- gsub(pattern, "\\1^\\2", colnames(sample))

  sample <- sample %>%
    left_join(disease_rr_lookup,  by = c("id", "age", "sex")) %>%
    left_join(diabetes_rr_lookup, by = c("id", "age", "sex")) %>%
    select(id, age, sex, irsd_quintile, starts_with("rr_"))

  pif_ind <- sample %>%
    pivot_longer(cols = starts_with("rr_"),
                 names_to = c("risk_type", "outcome"),
                 names_pattern = "rr_([^\\^]+)\\^(.*)",
                 values_to = "relative_risk") %>%
    # scope drop_na to the RR fields: a missing quintile must NOT remove the
    # person from the pooled PIF population
    drop_na(risk_type, outcome, relative_risk) %>%
    pivot_wider(names_from = risk_type, values_from = relative_risk,
                values_fill = list(relative_risk = 1)) %>%
    rename(pm25 = air_pollution_pm25, no2 = air_pollution_no2)

  # ---------------------------------------------------------------
  # 7. Aggregate and compute PIFs
  #      stratified: sex_age_group x irsd_quintile x outcome
  #      pooled    : sex_age_group x outcome  (irsd_quintile = NA)
  #    The pooled rows let calibration fall back where a stratified cell is
  #    sparse or absent, instead of zeroing the attributable burden there.
  # ---------------------------------------------------------------
  setDT(pif_ind)
  pif_ind[, `:=`(
    age_group     = sprintf("[%d,%d)", 5 * floor(age / 5), 5 * (floor(age / 5) + 1)),
    sex_age_group = sprintf("%s_[%d,%d)", sex, 5 * floor(age / 5), 5 * (floor(age / 5) + 1)),
    irsd_quintile = suppressWarnings(as.integer(irsd_quintile)))]

  if (!"disease"  %in% names(pif_ind)) pif_ind[, disease  := 1]
  if (!"diabetes" %in% names(pif_ind)) pif_ind[, diabetes := 1]
  pif_ind[is.na(disease),  disease  := 1]
  pif_ind[is.na(diabetes), diabetes := 1]

  options(scipen = 999)

  paf_cols <- c("pif_pa","pif_ndvi","pif_pm25","pif_no2","pif_noise",
                "pif_disease","pif_diabetes",
                "paf_combined_traditional","paf_combined_correct")

  .agg_pif <- function(dt, by_cols) {
    g <- dt[, .(
      total_pop         = .N,
      sum_rr_pa         = sum(physical_activity),
      sum_rr_ndvi       = sum(ndvi),
      sum_rr_pm25       = sum(pm25),
      sum_rr_no2        = sum(no2),
      sum_rr_noise      = sum(noise),
      sum_rr_disease    = sum(disease),
      sum_rr_diabetes   = sum(diabetes),
      sum_rr_individual = sum(physical_activity * ndvi * pm25 * no2 *
                              noise * disease * diabetes)
    ), by = by_cols]

    g[, `:=`(
      pif_pa       = 1 - (total_pop / sum_rr_pa),
      pif_ndvi     = 1 - (total_pop / sum_rr_ndvi),
      pif_pm25     = 1 - (total_pop / sum_rr_pm25),
      pif_no2      = 1 - (total_pop / sum_rr_no2),
      pif_noise    = 1 - (total_pop / sum_rr_noise),
      pif_disease  = 1 - (total_pop / sum_rr_disease),
      pif_diabetes = 1 - (total_pop / sum_rr_diabetes),
      paf_combined_traditional = 1 - (total_pop / sum_rr_individual))]

    g[, paf_combined_correct := 1 - ((1 - pif_pa) * (1 - pif_pm25) *
        (1 - pif_no2) * (1 - pif_noise) * (1 - pif_ndvi) *
        (1 - pif_disease) * (1 - pif_diabetes))]

    for (cc in paf_cols) set(g, which(!is.finite(g[[cc]])), cc, 0)
    g[]
  }

  pif_group_imd <- .agg_pif(pif_ind[!is.na(irsd_quintile)],
                            c("sex_age_group", "irsd_quintile", "outcome"))
  pif_group_all <- .agg_pif(pif_ind, c("sex_age_group", "outcome"))
  pif_group_all[, irsd_quintile := NA_integer_]

  rbind(pif_group_imd, pif_group_all, use.names = TRUE, fill = TRUE)[]
}
