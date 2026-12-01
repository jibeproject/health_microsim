require(tidyverse)
require(arrow)
require(plotly)
require(dplyr)
require(ggplot2)
require(readr)
require(dplyr)
require(purrr)
require(stringr)
library(esquisse)

##### Check longitudinal RRs ##########


# Define scenarios and years
SCEN <- c("base", "safeStreet", "green", "both")
YEAR <- c(2021, 2026, 2031, 2051)

# Base folder where all data is stored
base_path <- "manchester/health/processed/health_model_outcomes/microData_"

# Function to load and tag each dataset
read_and_tag <- function(scen, year) {
  file_path <- paste0(base_path, scen, "_5p_300625/microData/pp_rr_", year, ".csv")
  if (file.exists(file_path)) {
    read_csv(file_path, show_col_types = FALSE) %>%
      mutate(scen = scen, year = year)
  } else {
    warning(paste("File does not exist:", file_path))
    NULL
  }
}

library(dplyr)
library(tidyr)
library(stringr)

# RR variables
rr_vars <- names(pp_rr_all) %>% str_subset("^rr")

# Function to compute summary for one variable
summary_rr <- function(data, var) {
  data %>%
    select(year, scen, age_group5, id, !!sym(var)) %>%
    rename(value = !!sym(var)) %>%
    group_by(year, scen, age_group5) %>%
    summarize(
      variable = var,
      mean = mean(value, na.rm = TRUE),
      q05 = quantile(value, 0.05, na.rm = TRUE),
      q25 = quantile(value, 0.25, na.rm = TRUE),
      q50 = quantile(value, 0.50, na.rm = TRUE),
      q75 = quantile(value, 0.75, na.rm = TRUE),
      q95 = quantile(value, 0.95, na.rm = TRUE),
      min = min(value, na.rm = TRUE),
      max = max(value, na.rm = TRUE),
      .groups = "drop"
    )
}

# Apply across all rr variables
summary_table <- bind_rows(
  lapply(rr_vars, function(var) summary_rr(pp_rr_all, var))
)

View(summary_table)

library(ggplot2)
library(plotly)
library(dplyr)
library(purrr)
library(htmlwidgets)

# Filter dataset
summary_filtered <- summary_table %>%
  filter(!(age_group5 %in% c("0-4", "5-9", "10-14"))) %>%
  filter(year != 2051)

# List of unique rr_* variables
rr_vars <- summary_filtered %>%
  distinct(variable) %>%
  pull(variable)

# Set how many variables to show per page
vars_per_page <- 6
var_pages <- split(rr_vars, ceiling(seq_along(rr_vars) / vars_per_page))

# Create directory for output if saving
# Create output folder
dir.create("rr_variable_pages", showWarnings = FALSE)

# List of variables to loop over
rr_vars <- summary_table %>%
  distinct(variable) %>%
  pull(variable)

# Loop over each variable
walk(rr_vars, function(var) {
  
  # Filter data for this variable
  data_var <- summary_table %>%
    filter(variable == var)
  
  # Create plot
  p <- ggplot(data_var) +
    aes(x = age_group5, y = mean, colour = scen, group = scen) +
    geom_point() +
    facet_wrap(~ year, scales = "free_y") +
    scale_color_hue(direction = 1) +
    theme_minimal() +
    labs(
      title = paste("Mean RR by Age Group –", var),
      x = "Age Group",
      y = "Mean RR"
    )
  
  # Convert to interactive plot
  interactive_plot <- ggplotly(p)
  
  # Save as HTML
  saveWidget(
    interactive_plot,
    file = paste0("rr_variable_pages/rr_plot_", var, ".html"),
    selfcontained = TRUE
  )
})

#### TO DO: add all data, should be generated here reading from java ouput
### produce with summary_function

all_data <- arrow::open_dataset("Y:/HealthImpact/Data/Country/UK/JIBE_health_output_data//all_data.parquet/") |> to_duckdb() #|> collect()

### Try just keeping the same ids as in reference to see what keeping people alive is
### doing to diseases

### Do calculations only with the same individuals who are alive in reference and scenarios
### This is to check of the same people changes in disease 

#### Depression checking 1) Absolute difference in incidence and life years with disease
#### 2) Age standardised rates. 








####


# Step 1: Collect IDs from the reference scenario
reference_ids <- all_data %>%
  filter(scen == "reference") %>%
  pull(id) %>%
  unique()

# Step 2: Filter to keep only rows in non-reference scenarios for matching IDs
filtered_data <- all_data %>%
  filter(
    scen %in% c("green", "both", "safeStreet", "reference"),
    id %in% reference_ids
  ) %>% filter(value %in% "coronary_heart_disease") %>% 
  group_by(cycle, scen) %>%
  summarise(prevalence = count(id)) %>%
  group_by(scen) %>%
  summarise(sum(prevalence)) %>%
  collect()

## Calculate difference in life years with disease (decreases in all scenarios)

diabetes_prevalent_years <- all_data %>% filter(value %in% "diabetes") %>% 
                            group_by(cycle, scen) %>%
                            summarise(prevalence = count(id)) %>%
                            group_by(scen) %>%
                            summarise(sum(prevalence)) %>%
                                        collect()

## Calculate difference in life years with disease (decreases in all scenarios)

chd_prevalent_years <- filtered_data <- all_data %>%
  filter(
    scen %in% c("green", "both", "saferstreet"),
    id %in% reference_ids
  ) %>% filter(value %in% "coronary_heart_disease") %>% 
  group_by(cycle, scen) %>%
  summarise(prevalence = count(id)) %>%
  group_by(scen) %>%
  summarise(sum(prevalence)) %>%
  collect()

## Calculate difference in age standardised prevalence




# Use collect() after each dplyr function

#### Count people

people <- all_data |> 
  group_by(agegroup_cycle, gender, cycle, scen) |> 
  summarise(np = n_distinct(id[!value %in% c("dead", "null")])) |> 
  pivot_longer(cols = np) |> collect()

#### Incidence by cycle

count_inc <- all_data |> 
  group_by(id, value) |>  
  filter(cycle == min(cycle[cycle > 0])) |> 
  ungroup() |> 
  group_by(cycle, scen, value) |> 
  summarise(n = dplyr::n()) |> 
  collect()

#### Dead
##look at summary code 

backup <- count_inc

ggplot(count_inc) +
  aes(x = cycle, y = n, colour = scen) +
  geom_line() +
  scale_color_hue(direction = 1) +
  theme_minimal() +
  facet_wrap(vars(value))


#### Incidence analysis with ESP2013 standardisation


# Load data
df <- read_csv("Y:/HealthImpact/Data/Country/UK/JIBE_health_output_data/inc_but_death_grp.csv")

# Create 5-year age groups
df <- df %>%
  mutate(age_group5 = cut(
    age_cycle,
    breaks = seq(0, 100, by = 5),
    right = FALSE,
    include.lowest = TRUE,
    labels = paste(seq(0, 95, by = 5), seq(4, 99, by = 5), sep = "-")
  ))

# Extract reference population from cycle 0 and scen = "reference"
ref_weights <- df %>%
  filter(cycle == 1, scen == "reference") %>%
  group_by(age_group5) %>%
  summarize(ref_pop = sum(pop), .groups = "drop") %>%
  mutate(weight = ref_pop / sum(ref_pop))  # Normalize to get proportional weights

# Calculate crude incidence rates per 100,000
crude_rates <- df %>%
  group_by(cycle, scen, value, age_group5) %>%
  summarize(
    n = sum(n),
    pop = sum(pop),
    crude_rate = n / pop * 100000,
    .groups = "drop"
  )

# Join weights and compute age-standardised rates
std_rates <- crude_rates %>%
  inner_join(ref_weights %>% select(age_group5, weight), by = "age_group5") %>%
  group_by(cycle, scen, value) %>%
  summarize(
    age_std_rate = sum(crude_rate * weight),
    .groups = "drop"
  )

# plot
ggplotly(
  ggplot(std_rates %>% filter(value %in% c("all_cause_dementia", "breast_cancer", "copd", "coronary_heart_disease", 
                                           "depression", "diabetes", "lung_cancer", "stroke"))) +
    aes(x = cycle, y = age_std_rate, colour = scen) +
    geom_smooth(se=FALSE) +
    theme_minimal() +
    labs(
      title = "Age-standardised incidence rate (population year 1)",
      y = "Rate per 100,000",
      x = "Cycle"
    ) +
    facet_wrap(vars(value), scales = "free_y")
)

### Average age of onset

# Calculate unweighted average age at onset
average_age_onset_unweighted <- df %>% 
  group_by(scen, value, gender) %>% 
  summarize(
    avg_age_cycle = mean(age_cycle, na.rm = TRUE),
    .groups = "drop"
  )

# Calculate weighted average age at onset
average_age_onset_weighted <- df %>% 
  group_by(scen, value, gender) %>% 
  summarize(
    avg_age_cycle = weighted.mean(age_cycle,n, na.rm = TRUE),
    .groups = "drop"
  )

# Extract reference scenario
reference_onset <- average_age_onset_weighted %>%
  filter(scen == "reference") %>%
  rename(avg_age_ref = avg_age_cycle)

# Join with reference and calculate difference (in days)
average_age_onset_diff <- average_age_onset_weighted %>%
  left_join(reference_onset, by = c("value", "gender")) %>%
  mutate(
    age_diff = avg_age_cycle - avg_age_ref,
    age_diff_days = age_diff * 365
  )


