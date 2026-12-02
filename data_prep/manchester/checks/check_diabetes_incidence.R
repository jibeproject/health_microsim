###############################################################################
## data_prep/manchester/checks/check_diabetes_incidence.R
##
## Is the diabetes incidence in the calibrated transitions plausible, by age?
## Three things, by sex and 5-year age band, for the 2021 synthetic population:
##
##  1. MODEL INCIDENCE: rate_raw for diabetes from RATES_FILE (GBD North West,
##     disaggregated to LSOA, after section 6 of transitions_calibration.R),
##     averaged over people, per 1,000 population and per 1,000 at risk
##     (people without diabetes: rate / (1 - prevalence)). The microsimulation
##     applies the rate to people without diabetes, so "at risk" is the one to
##     compare with GP-record studies, which report per 1,000 person-years at
##     risk. Plus the expected new cases a year.
##
##  2. PREVALENCE: share of people with diabetes at the start, from
##     BASE_PREVALENCE_FILE (assign_prevalence.R, from GBD prevalence).
##
##  3. MINIMUM INCIDENCE THAT PREVALENCE IMPLIES: if prevalence rises with age,
##     people must be getting diabetes at least as fast as it rises:
##         incidence at risk >= (P[a+5] - P[a-5]) / 10 / (1 - P[a])
##     A lower bound: people with diabetes die faster, so the real incidence
##     must be higher still. (Read with care: it is cross-sectional, so cohort
##     differences also move it.) If the model's incidence is far below this,
##     the GBD incidence and prevalence curves do not agree with each other,
##     and diabetes prevalence will drift down in the microsimulation.
##
##  4. UK GP-RECORD STUDIES, where published figures are at hand (UK_REF
##     below; add rows, e.g. from Table 1 of the CPRD 2004-2021 preprint).
##
## Out (manchester/health/processed/comparison/):
##   diabetes_incidence_check.csv, diabetes_incidence_check.png
## Run from the project folder after transitions_calibration.R. Needs the RR
## file (X: drive) for the population.
###############################################################################

suppressPackageStartupMessages({
  library(data.table); library(ggplot2); library(here)
})
source(here("config/run_config.R"))   # RATES_FILE, BASE_PREVALENCE_FILE, rr_file(), read_pp_rr(), ZONES_FILE

OUT <- file.path(HEALTH_PROCESSED, "comparison")
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

# Published UK incidence of type 2 diabetes, per 1,000 person-years at risk.
UK_REF <- rbind(
  # THIN (GP records), 2000-2013; highest band 70-79, then 60-69, then 80-89.
  # Reported in Kilvert & Fox 2017, Practical Diabetes, doi 10.1002/pdi.2117
  data.table(source = "THIN 2000-13", sex = "male",   age_from = 70, age_to = 79, per_1000 = 12.7),
  data.table(source = "THIN 2000-13", sex = "female", age_from = 70, age_to = 79, per_1000 = 10.3),
  # CPRD (GP records), both sexes; highest band 65-74.
  # medRxiv 10.1101/2024.03.04.24303693
  data.table(source = "CPRD 2004",    sex = "male",   age_from = 65, age_to = 74, per_1000 = 12.80),
  data.table(source = "CPRD 2004",    sex = "female", age_from = 65, age_to = 74, per_1000 = 12.80),
  data.table(source = "CPRD 2021",    sex = "male",   age_from = 65, age_to = 74, per_1000 = 9.16),
  data.table(source = "CPRD 2021",    sex = "female", age_from = 65, age_to = 74, per_1000 = 9.16)
)

# ---- People: age, sex, LSOA21, diabetes at the start ----
message("Population: ", rr_file(REF_SCENARIO))
pop <- as.data.table(read_pp_rr(rr_file(REF_SCENARIO), cols = c("id", "age", "gender", "zone")))
zones <- fread(ZONES_FILE, select = c("oaID", "lsoa21cd"))
pop[zones, on = .(zone = oaID), lsoa21cd := i.lsoa21cd]
pop <- pop[!is.na(lsoa21cd)]
pop[, `:=`(sex = fifelse(as.integer(gender) == 1L, "male", "female"),
           age = pmin(as.integer(age), 100L))]

message("Baseline prevalence: ", BASE_PREVALENCE_FILE)
if (!file.exists(BASE_PREVALENCE_FILE)) stop("Not found: ", BASE_PREVALENCE_FILE, call. = FALSE)
prev <- fread(BASE_PREVALENCE_FILE, select = c("id", "diseases"))
diab_ids <- prev[grepl("(^| )diabetes( |$)", diseases), id]
pop[, diabetes := id %in% diab_ids]
message(format(sum(pop$diabetes), big.mark = ","), " people with diabetes at the start (",
        round(100 * mean(pop$diabetes), 2), "% of ", format(nrow(pop), big.mark = ","), ")")

# ---- Diabetes incidence for each person's LSOA, sex and age ----
message("Rates: ", RATES_FILE)
r <- fread(RATES_FILE, select = c("lsoa21cd", "sex", "age", "cause", "rate_raw"), showProgress = FALSE)
r <- r[cause == "diabetes"]
r[, `:=`(sex = fifelse(as.integer(sex) == 1L, "male", "female"), age = as.integer(age))]
pop[r, on = .(lsoa21cd, sex, age), rate_raw := i.rate_raw]
rm(r); gc(verbose = FALSE)
message(round(100 * mean(!is.na(pop$rate_raw)), 1), "% of people matched a diabetes rate")

# ---- By sex x 5-year age band ----
pop[, band := pmin(age %/% 5L * 5L, 95L)]
tab <- pop[!is.na(rate_raw), .(
  people         = .N,
  prevalence     = mean(diabetes),
  # expected new cases a year: the rate applied to people without diabetes
  new_cases      = sum(rate_raw[!diabetes]),
  per_1000_pop   = 1000 * mean(rate_raw)
), by = .(sex, band)][order(sex, band)]
tab[, per_1000_at_risk := 1000 * new_cases / (people * (1 - prevalence))]
tab[, implied_min_per_1000 := {
  p_up <- shift(prevalence, -1L); p_dn <- shift(prevalence, 1L)
  v <- 1000 * (p_up - p_dn) / 10 / (1 - prevalence)
  fifelse(is.finite(v) & v > 0, v, NA_real_)
}, by = sex]
tab[, ratio_model_to_implied := per_1000_at_risk / implied_min_per_1000]
tab[, age_band := ifelse(band == 95L, "95+", paste0(band, "-", band + 4L))]

out <- tab[, .(sex, age_band, people, prevalence_pct = round(100 * prevalence, 2),
               new_cases = round(new_cases, 1),
               per_1000_pop = round(per_1000_pop, 2),
               per_1000_at_risk = round(per_1000_at_risk, 2),
               implied_min_per_1000 = round(implied_min_per_1000, 2),
               ratio_model_to_implied = round(ratio_model_to_implied, 2))]
fwrite(out, file.path(OUT, "diabetes_incidence_check.csv"))

message("\nDiabetes, 2021 synthetic population, ages 40+ (incidence per 1,000 a year):")
print(out[as.integer(sub("[-+].*", "", age_band)) >= 40], nrows = 200)

tot <- tab[, .(new_cases = sum(new_cases)), by = .(old = fifelse(band >= 80L, "80+", "under 80"))]
message(sprintf("\nExpected new diabetes cases a year: %s in all (%s at 80+)",
                format(round(sum(tot$new_cases)), big.mark = ","),
                format(round(tot[old == "80+", new_cases]), big.mark = ",")))

message("\nUK GP-record studies (per 1,000 person-years at risk):")
print(UK_REF)
for (i in seq_len(nrow(UK_REF))) {
  ref <- UK_REF[i]
  m <- tab[sex == ref$sex & band >= ref$age_from & band + 4L <= ref$age_to,
           1000 * sum(new_cases) / sum(people * (1 - prevalence))]
  message(sprintf("  %-13s %-6s %d-%d: published %5.2f, model %5.2f (model / published = %.2f)",
                  ref$source, ref$sex, ref$age_from, ref$age_to, ref$per_1000, m, m / ref$per_1000))
}

# ---- Plot ----
lines <- melt(tab[band >= 30L], id.vars = c("sex", "band"),
              measure.vars = c("per_1000_at_risk", "implied_min_per_1000"),
              variable.name = "what", value.name = "per_1000")
lines[, what := factor(what, c("per_1000_at_risk", "implied_min_per_1000"),
                       c("Model incidence (rate_raw), per 1,000 at risk",
                         "Minimum incidence implied by the rise in prevalence"))]
ref_pts <- UK_REF[, .(sex, band_mid = (age_from + age_to + 1) / 2, x0 = age_from, x1 = age_to + 1,
                      per_1000, source)]
p <- ggplot() +
  geom_line(data = lines[!is.na(per_1000)], aes(band + 2.5, per_1000, colour = what), linewidth = 0.9) +
  geom_point(data = lines[!is.na(per_1000)], aes(band + 2.5, per_1000, colour = what), size = 1.3) +
  geom_segment(data = ref_pts, aes(x = x0, xend = x1, y = per_1000, yend = per_1000, linetype = source),
               colour = "black", linewidth = 0.7) +
  facet_wrap(~ sex) +
  scale_colour_manual(values = c("#2c7fb8", "#d95f0e")) +
  labs(x = "Age", y = "Diabetes incidence per 1,000 a year", colour = NULL,
       linetype = "UK GP-record studies",
       title = "Diabetes incidence by age: model vs prevalence and UK GP records",
       subtitle = "2021 synthetic population; model from the current transitions file (RATES_FILE)") +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom", legend.box = "vertical")
ggsave(file.path(OUT, "diabetes_incidence_check.png"), p, width = 11, height = 6, dpi = 150, bg = "white")
message("\nWritten to ", OUT, ": diabetes_incidence_check.csv, diabetes_incidence_check.png")
