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
##  4. UK GP RECORDS (CPRD), type 2 diabetes, both sexes, mean of 2018 and
##     2019: incidence per 1,000 registered people (all person time, so it is
##     compared with the model's new cases per 1,000 people) and prevalence,
##     by 10-year band (Tables 1 and 2 of medRxiv 10.1101/2024.03.04.24303693).
##
## Out (manchester/health/processed/comparison/):
##   diabetes_incidence_check.csv, diabetes_vs_cprd.csv, diabetes_incidence_check.png
## Run from the project folder after transitions_calibration.R. Needs the RR
## file (X: drive) for the population.
###############################################################################

suppressPackageStartupMessages({
  library(data.table); library(ggplot2); library(here)
})
source(here("config/run_config.R"))   # RATES_FILE, BASE_PREVALENCE_FILE, rr_file(), read_pp_rr(), ZONES_FILE

OUT <- file.path(HEALTH_PROCESSED, "comparison")
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

# CPRD, type 2 diabetes, both sexes: mean of 2018 and 2019.
# incidence per 1,000 registered people a year; prevalence per 100.
CPRD <- data.table(
  age_from  = c(25, 35, 45, 55, 65, 75, 85),
  age_to    = c(34, 44, 54, 64, 74, 84, 100),
  inc_1000  = c(1.03 + 1.05, 2.89 + 3.02, 5.85 + 6.01, 8.04 + 8.30, 8.70 + 8.96, 8.78 + 8.87, 6.81 + 7.20) / 2,
  prev_pct  = c(0.49 + 0.51, 1.90 + 1.93, 5.16 + 5.28, 10.14 + 10.24, 15.11 + 15.41, 19.79 + 19.79, 18.05 + 18.67) / 2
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

# ---- Against CPRD, by its 10-year bands, both sexes ----
cmp <- rbindlist(lapply(seq_len(nrow(CPRD)), function(i) {
  b <- CPRD[i]
  x <- pop[!is.na(rate_raw) & age >= b$age_from & age <= b$age_to]
  data.table(age_band = if (b$age_to >= 100) paste0(b$age_from, "+") else paste0(b$age_from, "-", b$age_to),
             model_new_per_1000 = round(1000 * sum(x$rate_raw[!x$diabetes]) / nrow(x), 2),
             cprd_inc_per_1000  = round(b$inc_1000, 2),
             model_prev_pct     = round(100 * mean(x$diabetes), 1),
             cprd_prev_pct      = round(b$prev_pct, 1))
}))
cmp[, `:=`(inc_model_over_cprd = round(model_new_per_1000 / cprd_inc_per_1000, 2),
           prev_model_over_cprd = round(model_prev_pct / cprd_prev_pct, 2))]
fwrite(cmp, file.path(OUT, "diabetes_vs_cprd.csv"))
message("\nModel vs CPRD (UK GP records, 2018-19), both sexes. Incidence: new cases a year")
message("per 1,000 people (CPRD's denominator is all registered people); prevalence: % at the start.")
print(cmp)

# ---- Plot: incidence and prevalence, model by sex vs CPRD (both sexes) ----
tab[, `:=`(new_per_1000_pop = 1000 * new_cases / people,
           implied_min_per_1000_pop = implied_min_per_1000 * (1 - prevalence))]
inc_l <- melt(tab[band >= 30L], id.vars = c("sex", "band"),
              measure.vars = c("new_per_1000_pop", "implied_min_per_1000_pop"),
              variable.name = "what", value.name = "value")
inc_l[, what := factor(what, levels = c("new_per_1000_pop", "implied_min_per_1000_pop"),
                       labels = c("Model", "Minimum implied by the rise in prevalence"))]
inc_l[, panel := "Incidence: new cases per 1,000 people a year"]
prev_l <- tab[band >= 30L, .(sex, band, what = factor("Model", levels = levels(inc_l$what)),
                             value = 100 * prevalence, panel = "Prevalence at the start, %")]
ln <- rbind(inc_l, prev_l)[!is.na(value)]
seg <- rbind(CPRD[age_from >= 25, .(x0 = age_from, x1 = pmin(age_to, 95) + 1, value = inc_1000,
                                    panel = "Incidence: new cases per 1,000 people a year")],
             CPRD[age_from >= 25, .(x0 = age_from, x1 = pmin(age_to, 95) + 1, value = prev_pct,
                                    panel = "Prevalence at the start, %")])
p <- ggplot() +
  geom_segment(data = seg, aes(x = x0, xend = x1, y = value, yend = value),
               colour = "black", linewidth = 0.8) +
  geom_line(data = ln, aes(band + 2.5, value, colour = sex, linetype = what), linewidth = 0.8) +
  facet_wrap(~ panel, scales = "free_y") +
  scale_colour_manual(values = c(female = "#d95f0e", male = "#2c7fb8")) +
  labs(x = "Age", y = NULL, colour = "Model, by sex", linetype = NULL,
       title = "Diabetes by age: model vs UK GP records",
       subtitle = "Black: CPRD 2018-19, both sexes, by 10-year band. Model: 2021 synthetic population, current transitions file") +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
ggsave(file.path(OUT, "diabetes_incidence_check.png"), p, width = 12, height = 5.5, dpi = 150, bg = "white")
message("\nWritten to ", OUT, ": diabetes_incidence_check.csv, diabetes_vs_cprd.csv, diabetes_incidence_check.png")
