library(tidyverse)  # Includes dplyr, tidyr, readr, ggplot2, purrr, etc.
library(readxl)   # Read/write Excel files
library(knitr)      # Report generation
library(gt)         # Pretty tables
library(here)       # File path management
library(base)       # Read RDS files
library(plotly)     # Interactive plots
library(htmlwidgets)#
library(arrow)


## Dead England 2018

# Import data from ONS
deaths_males <- read_xlsx(
  here("manchester/health/original/ons", "DeathsbyLSOAmidyear11to21.xlsx"),
  sheet = "2",
  skip = 2
)
deaths_females <- read_xlsx(
  here("manchester/health/original/ons", "DeathsbyLSOAmidyear11to21.xlsx"),
  sheet = "3",
  skip = 2
)


# Filter for 2018
deaths_males <- deaths_males |>
  filter(`Mid-year` %in% c(2018))
deaths_females <- deaths_females |> 
  filter(`Mid-year` %in% c(2018))

# Merge Males and Females data
deaths <- merge(deaths_males, deaths_females, by = c("LSOA code"))

rm(deaths_males, deaths_females)

# Reshape the data
deaths <- deaths |>
  pivot_longer(cols = c(starts_with("Males"), starts_with("Females")),  
               names_to = c("gender", "age"),                          
               names_pattern = "(Males|Females) (.+)",                 
               values_to = "deaths")

# Final data clean up 
deaths_england <- deaths |>
  filter(!str_starts(`LSOA code`, "W")) %>% # Remove Wales
  select(
    lsoa_code = `LSOA code`,                     
    lsoa_name = `LSOA name.x`,                   
    gender,                
    age,
    deaths) %>% 
  mutate(age = case_when(
    age %in% c("under 1", "01 to 04") ~ "00 to 04", 
    TRUE ~ age
  )) |>
  group_by(lsoa_code, lsoa_name, age, gender) |>
  summarize(deaths = sum(deaths),.groups = "drop") |>
  ungroup()

## Deaths Greater Manchester by LSOA

msoa <- read.csv(here('manchester/health/original/ons/lsoa_2011.csv'))

msoa <- msoa |>
  select(2:7) |>
  distinct() |> 
  rename(lsoa_code = LSOA11CD, 
         lsoa_name = LSOA11NM)

deaths_manchester_lsoa <- deaths_england |> left_join(msoa) |>
  filter(
    str_starts(LAD11NM, "Bolton") |
      str_starts(LAD11NM, "Bury") |
      str_starts(LAD11NM, "Manchester") |
      str_starts(LAD11NM, "Oldham") |
      str_starts(LAD11NM, "Rochdale") |
      str_starts(LAD11NM, "Salford") |
      str_starts(LAD11NM, "Stockport") |
      str_starts(LAD11NM, "Tameside") |
      str_starts(LAD11NM, "Trafford") |
      str_starts(LAD11NM, "Wigan"))


deaths_manchester_lsoa <- deaths_manchester_lsoa |> left_join(msoa) |>
  filter(
    str_starts(LAD11NM, "Bolton") |
      str_starts(LAD11NM, "Bury") |
      str_starts(LAD11NM, "Manchester") |
      str_starts(LAD11NM, "Oldham") |
      str_starts(LAD11NM, "Rochdale") |
      str_starts(LAD11NM, "Salford") |
      str_starts(LAD11NM, "Stockport") |
      str_starts(LAD11NM, "Tameside") |
      str_starts(LAD11NM, "Trafford") |
      str_starts(LAD11NM, "Wigan"))

## Reference population 100% dead

dead_modeled <-  arrow::open_dataset("Y:/HealthImpact/Data/Country/UK/JIBE_health_output_data/inc_death_cyc_lsoa.parquet/") |> to_duckdb() |>
  collect() |> filter(cycle == 2)

## Compare lsoas

lsoa_modelled <- dead_modeled |> 
  distinct(lsoa21cd)

lsoa_input <- deaths_manchester_lsoa |>
  distinct(lsoa_code)

diff_lsoa <- anti_join(lsoa_input, lsoa_modelled |> rename(lsoa_code = lsoa21cd))


## join data modelled and data input 

### Rename all variable in original data to match modeled data columns

dead_modeled <- dead_modeled |> rename(lsoa_code = lsoa21cd, 
                                       age = agegroup_cycle, 
                                       deaths = total_n)

deaths_manchester_lsoa <- deaths_manchester_lsoa |>
  mutate(age = case_when(
    age == "over 85" ~ "85+",
    TRUE ~ str_replace_all(age, " to ", "-") %>%
      str_replace("^0", "")   # Remove leading zero if present
  )) |>
  mutate(gender = case_when(gender == "Males" ~ 1,
                            gender == "Females" ~ 2))
                          