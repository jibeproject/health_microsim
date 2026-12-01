###############################################################################
# add_imd_to_transitions.R
#
# Joins health_transitions_manchester_*.csv with deprivation.csv (IMD 2019),
# aggregates rates to (age, sex, cause, imd_decile), and plots one chart per
# cause with rate vs age and a line per IMD decile.
#
# WHAT TO KNOW BEFORE YOU READ THE PLOTS
# --------------------------------------
# 1) The input rates are constant within each Local Authority District (i.e.
#    every LSOA in Manchester carries the same rate at a given age x sex x
#    cause). Aggregating by IMD decile therefore reflects which LADs supply
#    more LSOAs to which deciles, not within-neighbourhood heterogeneity.
#
# 2) ~3.9% of LSOA codes in the transitions file are LSOA 2021 codes that did
#    not exist in 2011 (when IMD 2019 was published). They get no IMD decile
#    and are dropped from the aggregation. Match rate is reported below.
#
# 3) Decile 1 = most deprived by ONS convention.
###############################################################################

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(scales)
})

# -------- Paths (edit if your files are elsewhere) ---------------------------
HT_FILE   <- "data/health_transitions_manchester_05122025.csv"
IMD_FILE  <- "data/deprivation.csv"
AGG_OUT   <- "data/health_transitions_by_imd.csv"
PLOT_DIR  <- "plots/transitions_by_imd"

dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

# -------- 1. Load -----------------------------------------------------------
message("Reading health transitions ...")
ht <- fread(HT_FILE,
            select = c("age", "sex", "lsoa21cd", "LAD22NM",
                       "cause", "rate", "rate_raw"))

message("Reading IMD deprivation lookup ...")
imd <- fread(IMD_FILE, select = c("lsoa_code", "imd_decile"))
setnames(imd, "lsoa_code", "lsoa21cd")  # join on the same column name

# -------- 2. Join and report match quality ---------------------------------
ht_imd <- merge(ht, imd, by = "lsoa21cd", all.x = TRUE)

n_total     <- nrow(ht_imd)
n_with_imd  <- sum(!is.na(ht_imd$imd_decile))
n_lsoa_miss <- uniqueN(ht_imd$lsoa21cd[is.na(ht_imd$imd_decile)])

cat(sprintf(
  "\n--- Join quality ---\n  rows total:        %s\n  rows with IMD:     %s (%.1f%%)\n  LSOAs unmatched:   %d  (LSOA21 codes not in IMD 2019)\n\n",
  format(n_total, big.mark = ","),
  format(n_with_imd, big.mark = ","),
  100 * n_with_imd / n_total,
  n_lsoa_miss
))

# -------- 3. Aggregate to (age, sex, cause, imd_decile) --------------------
# Mean across LSOAs in each decile. With LAD-uniform rates this is equivalent
# to an LSOA-count-weighted mean of LAD rates, which is sensible without
# population denominators.
ht_agg <- ht_imd[
  !is.na(imd_decile),
  .(rate     = mean(rate,     na.rm = TRUE),
    rate_raw = mean(rate_raw, na.rm = TRUE),
    n_lsoa   = .N),
  by = .(age, sex, cause, imd_decile)
]
setorder(ht_agg, cause, sex, imd_decile, age)

fwrite(ht_agg, AGG_OUT)
message(sprintf("Wrote aggregated table (%s rows) -> %s",
                format(nrow(ht_agg), big.mark = ","), AGG_OUT))

# -------- 4. Plotting helper -----------------------------------------------
plot_cause <- function(ht_agg, cause_name,
                       rate_col = c("rate", "rate_raw"),
                       use_log  = TRUE,
                       age_min  = 20, age_max = 90) {
  
  rate_col <- match.arg(rate_col)
  d <- ht_agg[cause == cause_name & age >= age_min & age <= age_max]
  if (!nrow(d)) {
    warning("No data for cause: ", cause_name); return(invisible(NULL))
  }
  
  d[, imd_decile := factor(
    imd_decile,
    levels = 1:10,
    labels = c("1 (most deprived)", as.character(2:9), "10 (least deprived)")
  )]
  d[, sex_label := factor(sex, levels = c(1, 2), labels = c("Male", "Female"))]
  
  p <- ggplot(d, aes(x = age, y = .data[[rate_col]],
                     colour = imd_decile, group = imd_decile)) +
    geom_line(linewidth = 0.6) +
    facet_wrap(~ sex_label) +
    scale_colour_brewer(palette = "RdYlBu", direction = -1,
                        name = "IMD decile") +
    labs(title = paste("Transition rate —", cause_name),
         subtitle = sprintf("Source: health_transitions_manchester (%s); IMD 2019", rate_col),
         x = "Age (years)",
         y = "Rate (per person-year)") +
    theme_minimal(base_size = 11) +
    theme(legend.position    = "right",
          panel.grid.minor   = element_blank(),
          plot.title         = element_text(face = "bold"),
          plot.subtitle      = element_text(colour = "grey40", size = 9),
          strip.text         = element_text(face = "bold"))
  
  if (use_log) {
    p <- p + scale_y_log10(labels = label_number(accuracy = 0.0001))
  } else {
    p <- p + scale_y_continuous(labels = label_number(accuracy = 0.0001))
  }
  p
}

# -------- 5. Single cause (interactive) ------------------------------------
# print(plot_cause(ht_agg, "coronary_heart_disease"))
# print(plot_cause(ht_agg, "all_cause_mortality"))

# -------- 6. Save one PNG per cause ----------------------------------------
causes <- sort(unique(ht_agg$cause))
message("Plotting ", length(causes), " causes ...")
for (cn in causes) {
  p <- plot_cause(ht_agg, cn)
  if (is.null(p)) next
  ggsave(file.path(PLOT_DIR, paste0(cn, ".png")), p,
         width = 9, height = 5, dpi = 150)
}
message("Done. Plots in: ", PLOT_DIR)

# -------- 7. Combined facet view (all causes on one grid) ------------------
combined <- ht_agg[age >= 20 & age <= 90]
combined[, imd_decile := factor(
  imd_decile, levels = 1:10,
  labels = c("1 (most deprived)", as.character(2:9), "10 (least deprived)")
)]
combined[, sex_label := factor(sex, levels = c(1, 2),
                               labels = c("Male", "Female"))]

p_all <- ggplot(combined,
                aes(x = age, y = rate,
                    colour = imd_decile, group = imd_decile)) +
  geom_line(linewidth = 0.4) +
  facet_grid(cause ~ sex_label, scales = "free_y", switch = "y") +
  scale_y_log10(labels = label_number(accuracy = 0.0001)) +
  scale_colour_brewer(palette = "RdYlBu", direction = -1, name = "IMD decile") +
  labs(title = "Health transition rates by age, sex, and IMD decile",
       x = "Age (years)", y = NULL) +
  theme_minimal(base_size = 9) +
  theme(legend.position = "bottom",
        panel.grid.minor = element_blank(),
        strip.text.y.left = element_text(angle = 0, hjust = 1, size = 7),
        strip.placement = "outside",
        plot.title = element_text(face = "bold"))

ggsave(file.path(PLOT_DIR, "_all_causes_facet.png"), p_all,
       width = 11, height = 16, dpi = 150)
message("Combined facet plot -> ", file.path(PLOT_DIR, "_all_causes_facet.png"))
