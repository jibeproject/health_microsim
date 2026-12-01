suppressPackageStartupMessages({
  library(tidyverse)
  library(arrow)
  library(DT)
  library(purrr)
  library(stringr)
  library(esquisse)
  library(ggplot2)
  library(plotly)
  library(readr)
  library(rlang)
})

options(scipen=999)

transitions <- read_csv("Y:/HealthImpact/Data/Country/UK/JIBE_health_input_data/health_transitions_manchester_240725.csv")

transitions_depression <- transitions |> filter(cause == "depression") |> 
  rename(lad= LSOA11CD) |> select(age,sex, lad, cause, rate, rate_raw) |>
  group_by(age, sex, cause, lad) |>
  summarise(rate = mean(rate), 
            rate_raw = mean(rate_raw)) |>
  pivot_longer(values_to = "rate", 
               cols = c("rate", "rate_raw"))

  
ggplotly(ggplot(transitions_depression |> filter (sex ==2)) +
  aes(x = age, y = rate, colour = name) +
  geom_point() +
  scale_color_hue(direction = 1) +
  theme_minimal() +
  facet_wrap(vars(lad), scales = "free_y"))

  
transitions_mortality <- transitions |> filter(cause == "all_cause_mortality") |> 
    select(age,sex, lsoa21cd, cause, rate, rate_raw) |>
    pivot_longer(values_to = "rate", 
                 cols = c("rate", "rate_raw"))


ggplotly(ggplot(transitions_mortality) +
  aes(x = age, y = rate, colour = name, group = lsoa21cd) +
  geom_line() +
  scale_color_hue(direction = 1) +
  theme_minimal())



## test high transitions 

# Starting with 1000 people, each cycle 5% chance to transition
set.seed(1)
n <- 1000
p <- 0.05
cycles <- 50
new_cases <- numeric(cycles)
at_risk <- n

for (t in 1:cycles) {
  transitions <- rbinom(1, at_risk, p)
  new_cases[t] <- transitions
  at_risk <- at_risk - transitions
}

plot(new_cases, type = "l", main = "New Transitions Over Time")
