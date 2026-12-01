library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)

### Graphs of assigned rr to synthetic populations (DO THE SAME FOR EXPOSURES)

pp_rr_2021_base <- read_csv("Y:/HealthImpact/Data/Country/UK/JIBE/manchester/scenOutput/base/microData/pp_rr_2021.csv")

pp_rr_2021_ss <- read_csv("Y:/HealthImpact/Data/Country/UK/JIBE/manchester/scenOutput/safeStreet/microData/pp_rr_2021.csv")

pp_rr_2021_green <- read_csv("Y:/HealthImpact/Data/Country/UK/JIBE/manchester/scenOutput/green/microData/pp_rr_2021.csv")

pp_rr_2021_both <- read_csv("Y:/HealthImpact/Data/Country/UK/JIBE/manchester/scenOutput/both/microData/pp_rr_2021.csv")



library(dplyr)
library(purrr)
library(tidyr)
library(readr)
library(stringr)

# Put your datasets in a named list
rr_sets <- list(
  reference  = pp_rr_2021_base,
  safeStreet = pp_rr_2021_ss,
  green      = pp_rr_2021_green,
  both       = pp_rr_2021_both
)

# Pick which RR columns to summarise (all that start with "rr_")
metrics <- names(pp_rr_2021_base)[startsWith(names(pp_rr_2021_base), "rr_")]
# If you want a subset, override `metrics`, e.g.:
# metrics <- c("rr_NDVI_all_cause_mortality","rr_NOISE_stroke")

# Helper: summary stats for a numeric vector (full sample, no sampling)
sum_stats <- function(x) {
  x <- x[is.finite(x)]
  qs <- quantile(x, probs = c(0.05, 0.25, 0.50, 0.75, 0.95), na.rm = TRUE, names = FALSE)
  tibble(
    n       = length(x),
    mean = mean(x),
    min     = min(x, na.rm = TRUE),
    p05     = qs[1],
    q25     = qs[2],
    median  = qs[3],
    q75     = qs[4],
    p95     = qs[5],
    max     = max(x, na.rm = TRUE)
  )
}

# Compute summaries for every (metric × scenario)
rr_summary <- map_dfr(metrics, function(m) {
  map_dfr(names(rr_sets), function(scen) {
    v  <- rr_sets[[scen]][[m]]
    ss <- sum_stats(v)
    mutate(ss, metric = m, scen = scen, .before = 1)
  })
}) %>%
  mutate(metric_label = metric %>%
           str_remove("^rr_") %>% str_replace_all("_", " ") %>% str_to_sentence())

# ---- How to use the results ----

# 1) One long tidy table (all metrics × scenarios)
#    View head:
rr_summary %>% arrange(metric, scen) %>% print(n = 40)

# 2) Wide comparison table for a single metric (stats as rows, scenarios as columns)
summary_wide <- function(metric_name) {
  rr_summary %>%
    filter(metric == metric_name) %>%
    select(scen, min, p05, q25, median, q75, p95, max) %>%
    pivot_longer(-scen, names_to = "stat", values_to = "value") %>%
    pivot_wider(names_from = scen, values_from = value) %>%
    arrange(match(stat, c("min","p05","q25","median","q75","p95","max")))
}
# Example:
summary_wide("rr_NDVI_all_cause_mortality")

# 3) Save everything to CSV for Excel/Sheets
readr::write_csv(rr_summary, "rr_summary_by_scenario.csv")