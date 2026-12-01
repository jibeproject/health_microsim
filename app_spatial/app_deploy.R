rsconnect::deployApp(
  appDir  = "app_spatial",
  appName = "healthmicrosim",   # reuse the existing slot
  appFiles = c(
    "app.R",
    # every .rds that app.R reads (see prep_data_spatial/ for the scripts)
    "exposure_medians_by_lsoa.rds",   # 01_preprocess_medians.R
    "lsoa_profile.rds",               # 01b_demographics.R
    "lad_profile.rds",                # 01b_demographics.R
    "lad_imd_metric.rds",             # 01c_lad_imd_metric.R
    "lad_metrics_by_scenario.rds",    # 01d_lad_metrics.R
    "gm_metrics_by_scenario.rds",     # 01d_lad_metrics.R
    "gm_metrics_by_gender.rds",       # 01d_lad_metrics.R
    "lad_metrics_by_gender.rds",      # 01d_lad_metrics.R
    "gm_lsoa_boundaries.rds",         # 02_get_boundaries.R
    "gm_lad_boundaries.rds",          # 02_get_boundaries.R
    "home_exposure_by_lsoa.rds",      # 01e_home_exposure.R
    "home_exposure_by_lad.rds"        # 01e_home_exposure.R
  )
)
