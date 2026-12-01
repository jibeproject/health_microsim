# Load libraries
library(tidyverse)
library(future.apply)
library(here)
library(arrow)
library(tictoc)
library(data.table)
library(stringi)
library(future)

# Parallel plan

available_cores <- as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", unset = 4))

# Use multicore if available, otherwise fallback to multisession
if (.Platform$OS.type == "unix") {
  future::plan(multicore, workers = min(available_cores, parallel::detectCores()))
} else {
  future::plan(multisession, workers = min(available_cores, parallel::detectCores()))
}

options(future.globals.maxSize = +Inf)

# Setup paths and scenario
args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 0) stop("No scenario name provided!") else SCEN_SHORT_NAME <- args[1]
cat("\U0001F535 Running scenario:", SCEN_SHORT_NAME, "\n")

FILE_PATH_BELEN <- TRUE
FILE_PATH_HPC <- FALSE


path_belen <- paste0("manchester/health/processed/")
path_hpc <- paste0("health_date")

path <- ifelse(FILE_PATH_BELEN, path_belen, path_hpc)

sample_prop <- 0.000000001
n.c <- 2
DISEASE_RISK <<- TRUE

SCEN_SHORT_NAME <- "base"

output_dir <- here("manchester/health/processed/", SCEN_SHORT_NAME)
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
OUTPUT_PATH <- output_dir

# Load data
dir_path <- ifelse(SCEN_SHORT_NAME == "base", "reference", SCEN_SHORT_NAME)

synth_pop <- read_csv(here(paste0(path, SCEN_SHORT_NAME, "_pp_exposure_RR_2021.csv")))
hd <- read_csv(here(paste0(path, "health_transitions_manchester.csv")))
prev <- read_csv(here(paste0(path, "base_prevalence_id_clean_230725.csv")))
zones <- read_csv(here(paste0(path, "zoneSystem.csv")))
disease_risks <- read_csv(here(paste0(path, "mod_disease_risks.csv")))

# Convert to data.table
setDT(synth_pop)
setDT(hd)
setDT(prev)
setDT(zones)
setDT(disease_risks)

# Preprocess health data
prep_health_data <- function(hd) {
  if (!is.data.table(hd)) hd <- as.data.table(hd)
  if ("lsoa21cd" %in% names(hd)) {
    hd[, lookup_key := paste(age, sex, cause, lsoa21cd, measure, sep="|")] # changed location_code to lsoa21cd (Belen 24/07/25)
  } else {
    hd[, lookup_key := paste(age, sex, cause, measure, sep="|")]
  }
  setkey(hd, lookup_key)
  return(hd)
}

prep_disease_risks <- function(disease_risks) {
  if (!is.data.table(disease_risks)) disease_risks <- as.data.table(disease_risks)
  return(disease_risks)
}

# Minor cleaning
synth_pop <- synth_pop |> mutate(agegroup = cut(age, c(0,25,45,65,85,Inf), right=FALSE, include.lowest=TRUE)) |>
  rename(sex = gender)
colnames(synth_pop) <- gsub("parkinson's_disease", "parkinson", colnames(synth_pop))
hd$cause <- gsub("head_neck_cancer", "head_and_neck_cancer", hd$cause)

hd <<- prep_health_data(hd)
disease_risks <<- prep_disease_risks(disease_risks)

# Multiply RR columns
multiply_columns_with_suffix <- function(df, suffix) {
  columns_to_multiply <- names(df)[str_detect(names(df), paste0("_", suffix, "$"))]
  if (length(columns_to_multiply) > 0) {
    new_column_name <- paste0("all_path_", suffix)
    df[, (new_column_name) := apply(.SD, 1, function(row) {
      row[is.na(row)] <- "0"
      numeric_lists <- lapply(row, function(cell) as.numeric(unlist(str_split(cell, ",\\s*"))))
      element_wise_product <- Reduce(function(x, y) mapply(`*`, x, y), numeric_lists)
      paste(element_wise_product, collapse = ",")
    }), .SDcols = columns_to_multiply]
    df[, (columns_to_multiply) := NULL]
  }
  return(df)
}

process_all_suffixes <- function(df, cause_df) {
  suffixes <- unique(cause_df$cause)
  for (suffix in suffixes) {
    df <- multiply_columns_with_suffix(df, suffix)
  }
  return(df)
}

synth_pop <- process_all_suffixes(synth_pop, unique(hd[, .(cause)]))
names(synth_pop) <- str_replace(names(synth_pop), "^all_path_|pm_|ap_|pa_|PHYSICAL_ACTIVITY_|AIR_POLLUTION_", "")
synth_pop <- tibble::rowid_to_column(synth_pop, "rowname")

# Merge diseases
synth_pop <- synth_pop[prev[, .(id, diseases)], on = .(rowname = id)]
synth_pop[, diseases := fifelse(is.na(diseases), "healthy", diseases)]

# Subsample
if (sample_prop > 0) {
  synth_pop <- synth_pop[, .SD[sample(.N, max(1, .N * sample_prop))], by = .(agegroup, gender, ladcd)]
}
synth_pop <- synth_pop |> rename(sex = gender) |> arrange(id)
n.i <- nrow(synth_pop)

# Initialize state matrix
m <- matrix(NA_character_, nrow=n.i, ncol=n.c+1,
            dimnames=list(paste0("id", 1:n.i), paste0("c", 0:n.c)))

td <- synth_pop[, .(id, diseases)][, diseases := fifelse(is.na(diseases), "healthy", diseases)]
setorder(td, id)
rownames(m) <- td$id
m[,1] <- td$diseases

diseases <- unique(hd$cause)

# Pre-split RR values
generate_split_rr_list <- function(synth_pop, diseases) {
  split_rr_list <- list()
  for (dis in diseases) {
    split_rr_list[[dis]] <- lapply(synth_pop[[dis]], function(x) {
      if (is.na(x)) return(rep(0, 100))
      as.numeric(unlist(strsplit(x, ",\\s*")))
    })
  }
  return(split_rr_list)
}

# Vectorized transition function
get_state_vectorized <- function(rd, cycle, cause, cm, ind_spec_rate, cause_risk=1, split_rr_list) {
  prev_state <- as.character(cm[, 1])
  curr_state <- as.character(cm[, 2])
  current_age <- (as.numeric(rd[, "age"]) + cycle)
  
  dis_rate <- sapply(split_rr_list[[cause]], function(rr_vec) {
    rr_vec[min(cycle, length(rr_vec))]
  }) * ind_spec_rate * cause_risk
  
  dis_prob <- 1 - exp(-dis_rate)
  
  result <- ifelse(is.na(curr_state), prev_state, curr_state)
  already_dead <- (!is.na(curr_state) & (prev_state == 'dead' | curr_state == 'dead') | current_age >= 100)
  transition_condition <- !already_dead & !is.na(dis_prob) & (runif(length(dis_prob)) < dis_prob)
  
  if (cause == "all_cause_mortality") {
    result[transition_condition] <- "dead"
  } else {
    to_update <- which(transition_condition)
    if (length(to_update) > 0) {
      curr_state_upd <- curr_state[to_update]
      curr_state_upd[is.na(curr_state_upd)] <- prev_state[to_update][is.na(curr_state_upd)]
      has_cause <- stri_detect_fixed(curr_state_upd, cause)
      new_states <- ifelse(has_cause, curr_state_upd, stri_trim(stri_paste(cause, " ", curr_state_upd)))
      new_states <- stri_replace_all_regex(new_states, "\\s+", " ")
      result[to_update] <- stri_trim(new_states)
    }
  }
  result[already_dead] <- "dead"
  return(result)
}

# Run simulation
run_simulation <- function(synth_pop, m, hd, disease_risks, n.c, diseases, DISEASE_RISK=TRUE) {
  synth_matrix <- as.matrix(synth_pop)
  split_rr_list <- generate_split_rr_list(synth_pop, diseases)
  
  for (incyc in 1:n.c) {
    future.apply::future_lapply(diseases, function(dis) {
      current_age <- as.numeric(synth_matrix[, "age"]) + incyc - 1
      location_col <- ifelse(dis == "all_cause_mortality", "lsoa21cd", "lsoa21cd")
      
      lookup_keys <- paste(current_age, synth_matrix[, "sex"], dis,
                           synth_matrix[, location_col],
                           ifelse(dis == "all_cause_mortality", "deaths", "incidence"),
                           sep="|")
      
      filtered_rates <- merge(
        data.table(lookup_key = lookup_keys),
        hd[, .(lookup_key, rate)],
        by = "lookup_key",
        all.x = TRUE,
        sort = FALSE
      )[, rate]
      filtered_rates[is.na(filtered_rates)] <- 0
      
      risk_factors <- rep(1, nrow(synth_matrix))
      
      if (DISEASE_RISK) {
        if (dis == "all_cause_mortality") {
          age_condition <- current_age >= 40 & current_age <= 70
          if (any(age_condition)) {
            prev_states <- m[age_condition, paste0("c", incyc - 1)]
            disease_lists <- stri_split_fixed(prev_states, " ")
            disease_lists <- lapply(disease_lists, function(x) stri_replace_all_regex(x, ".*cancer.*|myeloid_leukemia|myeloma", "cancer"))
            disease_risks_subset <- disease_risks[outcome == dis]
            risk_factors[age_condition] <- vapply(seq_along(disease_lists), function(idx) {
              dl <- disease_lists[[idx]]
              if (length(dl) == 0) return(1)
              matched <- vapply(disease_risks_subset$risk_factor, function(rf) any(stri_detect_fixed(dl, rf)), logical(1))
              prod(disease_risks_subset[matched, relative_risk], na.rm=TRUE)
            }, numeric(1))
          }
        } else if (dis %in% c("coronary_heart_disease", "stroke")) {
          age_condition <- current_age >= 18
          if (any(age_condition)) {
            relevant_cases <- which(age_condition)
            prev_states <- m[relevant_cases, paste0("c", incyc - 1)]
            disease_lists <- stri_split_fixed(prev_states, " ")
            sex_strings <- ifelse(synth_matrix[relevant_cases, "sex"] == "1", "male", "female")
            risk_factors[relevant_cases] <- vapply(seq_along(disease_lists), function(idx) {
              dl <- disease_lists[[idx]]
              if (length(dl) == 0) return(1)
              local_outcome <- if (dis == "coronary_heart_disease") "coronary_heart_disease" else "stroke"
              disease_risks_subset <- disease_risks[outcome == local_outcome & sex == sex_strings[idx]]
              matched <- vapply(disease_risks_subset$risk_factor, function(rf) any(stri_detect_fixed(dl, rf)), logical(1))
              prod(disease_risks_subset[matched, relative_risk], na.rm=TRUE)
            }, numeric(1))
          }
        }
      }
      
      cm <- m[, c(paste0("c", incyc - 1), paste0("c", incyc))]
      m[, incyc + 1] <<- get_state_vectorized(
        rd=synth_matrix,
        cycle=incyc,
        cause=dis,
        cm=cm,
        ind_spec_rate=filtered_rates,
        cause_risk=risk_factors,
        split_rr_list=split_rr_list
      )
    }, future.seed=TRUE)
  }
  return(m)
}

# 🚀 RUN
tic()
m <- run_simulation(synth_pop, m, hd, disease_risks, n.c, diseases, DISEASE_RISK)
toc()

# Save
df <- as.data.frame(m)
df$id <- rownames(m)
output_file <- file.path(OUTPUT_PATH, paste0(SCEN_SHORT_NAME, "_nc", n.c, "_size", nrow(synth_pop)))
arrow::write_dataset(df, path = output_file, format = "parquet")
