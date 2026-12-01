# =============================================================================
# Presentation-ready plots for JIBE health-outcome exports
# Produces 8x8in PNGs (dpi 200) with large fonts, suitable for PowerPoint.
#
# WELL-LABELLED FILES (plotted below):
#   - ASR_diseases.csv            : cause x scenario  -> faceted bars by cause
#   - ASR_disease_IMD.csv         : cause x imd(1-5) x scenario -> faceted
#   - average_onset_ages.csv      : scenario x disease x onset age -> faceted
#
# NEEDS A ROW-LABEL KEY (placeholders at the bottom — fill in once known):
#   - differences_vs_reference.csv            (3 unlabelled measures/scenario)
#   - differences_vs_reference_injuries.csv   (3 unlabelled measures/scenario)
#   - differences_vs_reference_diseases.csv   (40 unlabelled rows/scenario)
#   - differences_vs_reference_IMD.csv        (15 unlabelled rows/scenario)
#   - differences_vs_reference_injuries_IMD.csv (15 unlabelled rows/scenario)
#   - dead_injuries_gender.csv                (3 unlabelled measures x gender)
# =============================================================================

library(ggplot2)
library(dplyr)
library(readr)
library(tidyr)
library(stringr)

in_dir  <- "C:/Users/mbzd2/OneDrive - University of Cambridge/presentations/AUM/files graphs/health"                 # folder with the export CSVs
out_dir <- "health_plots"      # where PNGs are written
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# ---- shared look & feel -----------------------------------------------------
scn_levels  <- c("reference", "goDutch", "green", "safeStreet")
scn_display <- c(reference = "Reference", goDutch = "Go Dutch",
                 green = "Green", safeStreet = "Safer Streets")
scn_colours <- c("Reference" = "#666666", "Go Dutch" = "#1b9e77",
                 "Green" = "#66a61e", "Safer Streets" = "#7570b3")

# tidy disease names: breast_cancer -> "Breast cancer"
nice_name <- function(x) {
  x <- gsub("_", " ", x)
  x <- gsub("copd", "COPD", x, ignore.case = TRUE)
  paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
}

scn_factor <- function(s)
  factor(scn_display[s], levels = unname(scn_display[scn_levels]))

theme_pres <- function(base = 18) {
  theme_bw(base_size = base) +
    theme(
      plot.title    = element_text(face = "bold", size = base + 8, hjust = 0.5),
      plot.subtitle = element_text(size = base + 1, hjust = 0.5, colour = "grey30"),
      strip.text    = element_text(face = "bold", size = base - 2),
      strip.background = element_rect(fill = "grey92", colour = NA),
      axis.title    = element_text(size = base),
      axis.text     = element_text(size = base - 3),
      axis.text.x   = element_text(angle = 30, hjust = 1),
      legend.title  = element_text(face = "bold", size = base - 1),
      legend.text   = element_text(size = base - 2),
      legend.position = "top",
      panel.grid.minor = element_blank()
    )
}
save_png <- function(p, name, w = 8, h = 8)
  ggsave(file.path(out_dir, name), p, width = w, height = h, dpi = 200, bg = "white")

# =============================================================================
# 1. ASR by disease (cause x scenario), faceted by cause
# =============================================================================
asr <- read_csv(file.path(in_dir, "export_age_standardised_rates_2026-06-25_ASR_diseases.csv"),
                show_col_types = FALSE) |>
  pivot_longer(c(goDutch, green, reference, safeStreet),
               names_to = "scen", values_to = "rate") |>
  mutate(cause = nice_name(cause), scenario = scn_factor(scen))

p_asr <- ggplot(asr, aes(scenario, rate, fill = scenario)) +
  geom_col(width = 0.75) +
  facet_wrap(~cause, scales = "free_y", ncol = 3) +
  scale_fill_manual(values = scn_colours, name = NULL) +
  labs(title = "Age-standardised rates by cause",
       subtitle = "per 100,000 (by scenario)", x = NULL, y = "Rate per 100,000") +
  theme_pres(16) +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
save_png(p_asr, "asr_by_disease.png", w = 11, h = 9)

# =============================================================================
# 2. ASR by disease x IMD quintile, faceted by cause (scenario = colour, imd = x)
# =============================================================================
asr_imd <- read_csv(file.path(in_dir, "export_age_standardised_rates_2026-06-25_ASR_disease_IMD.csv"),
                    show_col_types = FALSE) |>
  pivot_longer(c(goDutch, green, reference, safeStreet),
               names_to = "scen", values_to = "rate") |>
  mutate(cause = nice_name(cause), scenario = scn_factor(scen),
         imd = factor(imd10))

p_asr_imd <- ggplot(asr_imd, aes(imd, rate, colour = scenario, group = scenario)) +
  geom_line(linewidth = 1) + geom_point(size = 2.4) +
  facet_wrap(~cause, scales = "free_y", ncol = 3) +
  scale_colour_manual(values = scn_colours, name = NULL) +
  labs(title = "Age-standardised rates by deprivation",
       subtitle = "IMD 1 = most deprived ... 5 = least deprived",
       x = "IMD quintile", y = "Rate per 100,000") +
  theme_pres(15) + theme(axis.text.x = element_text(angle = 0))
save_png(p_asr_imd, "asr_by_disease_imd.png", w = 12, h = 9)

# =============================================================================
# 3. Average onset ages (scenario x disease) — col2 is the DISEASE name
# =============================================================================
onset <- read_csv(file.path(in_dir, "export_average_onset_ages_2026-06-25.csv"),
                  show_col_types = FALSE)
names(onset) <- c("scen", "disease", "onset_age")   # fix mislabelled header
onset <- onset |>
  mutate(disease = nice_name(disease), scenario = scn_factor(scen))

p_onset <- ggplot(onset, aes(scenario, onset_age, fill = scenario)) +
  geom_col(width = 0.75) +
  geom_text(aes(label = sprintf("%.1f", onset_age)), vjust = -0.3, size = 4.5) +
  facet_wrap(~disease, scales = "free_y", ncol = 3) +
  scale_fill_manual(values = scn_colours, name = NULL) +
  labs(title = "Mean age at disease onset", subtitle = "years (by scenario)",
       x = NULL, y = "Mean onset age (years)") +
  theme_pres(15) +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
save_png(p_onset, "onset_ages.png", w = 11, h = 9)

# =============================================================================
# DIVERGING-BAR HELPER for "differences vs reference" files
# Use once each file's rows are labelled. Expects a data frame with columns:
#   scenario (factor), measure (factor/char), value (numeric)
# =============================================================================
plot_diff <- function(df, title, subtitle = "vs Reference",
                      xlab = "Difference vs reference") {
  df <- df |> mutate(dir = ifelse(value >= 0, "Increase", "Decrease"))
  ggplot(df, aes(value, reorder(measure, value), fill = dir)) +
    geom_col(width = 0.7) +
    geom_vline(xintercept = 0, colour = "grey40") +
    facet_wrap(~scenario, ncol = 1, scales = "free_y") +
    scale_fill_manual(values = c(Increase = "#b2182b", Decrease = "#2166ac"),
                      name = NULL) +
    labs(title = title, subtitle = subtitle, x = xlab, y = NULL) +
    theme_pres(15) + theme(axis.text.x = element_text(angle = 0))
}

# =============================================================================
# 4. PLACEHOLDERS — fill the `measure` labels (order matters!) then uncomment
# =============================================================================

# --- 4a. main differences (3 measures per scenario) ---
# TODO: replace measure_labels with the real names IN ORDER, e.g.
# measure_labels <- c("Deaths", "Life-years gained", "...")
# d <- read_csv(file.path(in_dir,"export_differences_vs_reference_2026-06-25.csv"),
#               show_col_types = FALSE) |>
#   group_by(scen) |> mutate(measure = measure_labels[row_number()]) |> ungroup() |>
#   mutate(scenario = scn_factor(scen), value = cumulative_value,
#          measure = factor(measure, levels = measure_labels))
# save_png(plot_diff(d, "Health differences vs Reference"),
#          "diff_main.png", w = 8, h = 8)

# --- 4b. injuries differences (3 measures per scenario) ---
# TODO: injury_labels <- c("Fatal", "Serious", "Slight")   # confirm order
# di <- read_csv(file.path(in_dir,"export_differences_vs_reference_2026-06-25_injuries.csv"),
#                show_col_types = FALSE) |>
#   group_by(scen) |> mutate(measure = injury_labels[row_number()]) |> ungroup() |>
#   mutate(scenario = scn_factor(scen), value = cumulative_value,
#          measure = factor(measure, levels = injury_labels))
# save_png(plot_diff(di, "Injury differences vs Reference"),
#          "diff_injuries.png", w = 8, h = 8)

# --- 4c. diseases differences (40 per scenario = ? diseases x ? measures) ---
# TODO: need the row key. If it's 8 diseases x 5 measures (or similar),
# tell me the two dimensions and order and I'll add the reshape + facet.

# --- 4d. IMD differences (15 per scenario = 5 quintiles x 3 measures?) ---
# TODO: confirm it's 5 IMD quintiles x 3 measures, and the measure names/order.

# --- 4e. injuries x IMD differences (15 per scenario) ---
# TODO: same as 4d for injuries.

# --- 4f. dead/injuries by gender (3 measures x Female/Male per scenario) ---
# TODO: gender_measures <- c("Deaths", "Serious injuries", "Slight injuries")?
# dg <- read_csv(file.path(in_dir,"export_differences_vs_reference_2026-06-25_dead_injuries_gender.csv"),
#                show_col_types = FALSE) |>
#   group_by(scen, gender) |> mutate(measure = gender_measures[row_number()]) |> ungroup() |>
#   mutate(scenario = scn_factor(scen), value = cumulative_value)
# # grouped diverging bars by gender:
# p_g <- ggplot(dg, aes(value, measure, fill = gender)) +
#   geom_col(position = "dodge", width = 0.7) +
#   geom_vline(xintercept = 0, colour = "grey40") +
#   facet_wrap(~scenario, ncol = 1) +
#   scale_fill_manual(values = c(Female = "#d01c8b", Male = "#4dac26"), name = NULL) +
#   labs(title = "Differences vs Reference, by gender", x = "Difference", y = NULL) +
#   theme_pres(15) + theme(axis.text.x = element_text(angle = 0))
# save_png(p_g, "diff_gender.png", w = 8, h = 8)

message("Done. Wrote PNGs to: ", normalizePath(out_dir))