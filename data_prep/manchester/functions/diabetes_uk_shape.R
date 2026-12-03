###############################################################################
## data_prep/manchester/functions/diabetes_uk_shape.R
##
## Diabetes (type 2, as in GBD) at older ages: GBD North West falls much more
## steeply after 60-64 than UK GP records, for both incidence and prevalence
## (see checks/check_diabetes_incidence.R). This keeps GBD's LEVEL but, from
## age 60, does not let the rate fall below the AGE PATTERN of UK GP records:
##
##     new(a) = max( GBD(a),  GBD mean at 55-64  x  S(a) )     for a >= 60
##
## where S(a) is the UK rate at age a relative to the UK rate at 55-64,
## interpolated linearly between band midpoints and held flat after the last.
## Done separately in each area and sex, so the GBD level and the deprivation
## gradient between areas are kept. Below 60, and wherever GBD is already
## higher, GBD is unchanged. The max() keeps the curve continuous.
##
## Source: CPRD (UK GP records), type 2 diabetes, both sexes, mean of 2018 and
## 2019 (the GBD base year is 2018; 2020 was depressed by COVID-19):
##   Table 1 (incidence per 1,000 registered people, all person time) and
##   Table 2 (prevalence per 100 people) of "The descriptive epidemiology of
##   type 2 diabetes in the United Kingdom from 2004 to 2021", medRxiv 2024,
##   doi 10.1101/2024.03.04.24303693.
##
##   age band            55-64   65-74   75-84   85+
##   incidence 2018       8.04    8.70    8.78   6.81
##   incidence 2019       8.30    8.96    8.87   7.20
##   prevalence 2018     10.14   15.11   19.79  18.05
##   prevalence 2019     10.24   15.41   19.79  18.67
##
## CPRD gives the age pattern for both sexes together, so the same S(a) is
## used for men and women (each still at its own GBD level).
###############################################################################

# Band midpoints (85+ taken at 89.5) and the UK rate relative to 55-64
DIAB_UK_MID <- c(59.5, 69.5, 79.5, 89.5)
DIAB_UK_INC <- c(8.04 + 8.30, 8.70 + 8.96, 8.78 + 8.87, 6.81 + 7.20) / 2
DIAB_UK_PREV <- c(10.14 + 10.24, 15.11 + 15.41, 19.79 + 19.79, 18.05 + 18.67) / 2
DIAB_UK_INC_RATIO  <- DIAB_UK_INC  / DIAB_UK_INC[1]    # 1.00 1.08 1.08 0.86
DIAB_UK_PREV_RATIO <- DIAB_UK_PREV / DIAB_UK_PREV[1]   # 1.00 1.50 1.94 1.80
DIAB_UK_FROM <- 60L          # first age the UK pattern can raise the rate
DIAB_UK_REF_AGES <- 55:64    # GBD reference level: mean over these ages

# vals, ages: one area x sex, any order. ratio: DIAB_UK_INC_RATIO or
# DIAB_UK_PREV_RATIO. Returns vals with the UK floor applied from DIAB_UK_FROM.
diabetes_uk_floor <- function(vals, ages, ratio) {
  stopifnot(length(vals) == length(ages), length(ratio) == length(DIAB_UK_MID))
  ref <- mean(vals[ages %in% DIAB_UK_REF_AGES], na.rm = TRUE)
  if (!is.finite(ref) || ref <= 0) return(vals)
  s <- stats::approx(DIAB_UK_MID, ratio, xout = ages, rule = 2)$y
  i <- which(ages >= DIAB_UK_FROM & !is.na(vals))
  vals[i] <- pmax(vals[i], ref * s[i])
  vals
}
