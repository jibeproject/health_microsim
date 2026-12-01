set.seed(42)

# Parameters
population_size <- 1000
base_prob <- 0.1           # Baseline probability of disease
rr_mean <- 1.1             # Mean relative risk
rr_sd <- 0.02              # Standard deviation for parameter uncertainty
n_runs <- 100              # Number of simulation runs

# Function to simulate stochastic outcomes
simulate_cases <- function(prob, pop_size) {
  sum(rbinom(pop_size, size = 1, prob = prob))
}

# Run simulations
results <- data.frame(
  Run = 1:n_runs,
  Stochastic_Only = NA,
  Parameter_Only = NA,
  Both_Uncertainties = NA
)

for (i in 1:n_runs) {
  # Stochastic only: fixed RR
  prob1 <- base_prob * rr_mean
  results$Stochastic_Only[i] <- simulate_cases(prob1, population_size)
  
  # Parameter uncertainty only: sample RR, use deterministic outcome
  rr_sample <- rnorm(1, mean = rr_mean, sd = rr_sd)
  prob2 <- base_prob * rr_sample
  results$Parameter_Only[i] <- round(prob2 * population_size)
  
  # Both: sample RR, then simulate individual outcomes
  results$Both_Uncertainties[i] <- simulate_cases(prob2, population_size)
}

# View first few rows
head(results)

# Optional: plot the results
library(ggplot2)
library(tidyr)

results_long <- pivot_longer(results, -Run, names_to = "Scenario", values_to = "Cases")

ggplot(results_long, aes(x = Scenario, y = Cases)) +
  geom_boxplot(fill = "skyblue") +
  labs(title = "Comparison of Uncertainty Types in Disease Modeling",
       y = "Number of Cases", x = "Scenario") +
  theme_minimal()
