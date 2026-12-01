# `scripts/` — what each script does

Inventory of every script in `scripts/`, `scripts/test/` and `scripts/temporary results/`,
with its inputs, outputs and dependencies.

Generated 2026-08-03 by reading the scripts. Where a script is broken, unused or
duplicated elsewhere in the repo, that is flagged with ⚠️.

---

## Contents

1. [Pipeline overview](#1-pipeline-overview)
2. [Dependency graph](#2-dependency-graph)
3. [Dose–response / RR building blocks](#3-doseresponse--rr-building-blocks)
4. [Population prep — exposures → RRs, baseline disease states](#4-population-prep--exposures--rrs-baseline-disease-states)
5. [Transition rates & PIF calibration](#5-transition-rates--pif-calibration)
6. [The microsimulation](#6-the-microsimulation)
7. [Output post-processing](#7-output-post-processing)
8. [Plots & reports](#8-plots--reports)
9. [Shiny / app data prep](#9-shiny--app-data-prep)
10. [`scripts/test/` — input construction & validation](#10-scriptstest--input-construction--validation)
11. [`scripts/temporary results/`](#11-scriptstemporary-results)
12. [Shared input files](#12-shared-input-files)
13. [Cross-cutting observations](#13-cross-cutting-observations)

---

## 1. Pipeline overview

```
literature RRs
     │
     ▼
dose–response lookup tables  (health/*.csv)
     │
     ▼
exposures + RRs per person   ({scen}_pp_exposure_RR_2021.csv)
     │
     ├──▶ baseline prevalence  (prevalence_id.csv / base_prevalence_id_clean_*.csv)
     ├──▶ PIFs                 (run_pif_calc.R → pifs_*.csv)
     │         │
     │         ▼
     │    calibrated transition rates (health_transitions_manchester*.csv)
     │         │
     ▼         ▼
   MICROSIMULATION  ──▶  state_trans-*.parquet / all_data_*.parquet
                                │
                                ├──▶ post-processing (ASR, life years, deaths)
                                ├──▶ plots & Quarto reports
                                └──▶ Shiny app feeds (.qs2 / .parquet / .rds)
```

## 2. Dependency graph

Solid arrows = data files. Dotted arrows = `source()` calls.

```mermaid
graph TD
    %% ---------- dose-response ----------
    DRF[dose_response_functions_exposures.R]
    HEALTHCSV[(health/*.csv<br/>RR lookup tables)]
    PM[pm2.5_dose_response.R]
    NO2[NO2_dose_response.R]
    NOISE[noise_dose_response.R]
    NDVI[ndvi_dose_response.R]
    PRF[process_risk_factors.R]
    MODRISK[(mod_disease_risks.csv)]

    DRF --> HEALTHCSV
    HEALTHCSV --> PM
    HEALTHCSV --> NO2
    HEALTHCSV --> NOISE
    HEALTHCSV --> NDVI
    PRF --> MODRISK

    %% ---------- functions/ ----------
    PSOF["functions/<br/>process_silo_output_function.R"]
    MSF["functions/<br/>micro_sim_function.R"]
    PIFCALC["functions/pif_calc.R<br/>+ assing_rrs.R"]

    PM -.-> PSOF
    NO2 -.-> PSOF
    NOISE -.-> PSOF
    NDVI -.-> PSOF

    %% ---------- prep ----------
    SILOEXP[(SILO output:<br/>pp_exposure_2021.csv<br/>pp_rr_2021.csv)]
    PREP[prepare_data_microsim.R]
    TEMPPREP[temp_process_silo_output.R]
    PPRR[("{scen}_pp_exposure_RR_2021.csv")]
    PREVID[(prevalence_id.csv)]

    PSOF -.-> PREP
    PM -.-> TEMPPREP
    NO2 -.-> TEMPPREP
    NOISE -.-> TEMPPREP
    NDVI -.-> TEMPPREP
    SILOEXP --> PREP
    SILOEXP --> TEMPPREP
    PREP --> PPRR
    PREP --> PREVID
    TEMPPREP --> PPRR
    TEMPPREP --> PREVID

    ASSIGN[assign_prevalence.R]
    ASSIGNMEL[assign_prevalence_Melbourne.R]
    BASEPREV[(base_prevalence_id_clean_*.csv)]
    PPRR --> ASSIGN
    ASSIGN --> BASEPREV
    SILOEXP --> ASSIGNMEL

    %% ---------- transitions / PIF ----------
    RUNPIF[run_pif_calc.R]
    PIFCAL["pif_cal.R<br/>(unused)"]
    TRANSCAL[transitions_calibration.R]
    PIFS[(pifs_*.csv)]
    TRANSRAW[(health_transitions_manchester_raw.csv)]
    TRANS[(health_transitions_manchester*.csv<br/>calibrated)]

    PPRR --> RUNPIF
    PIFCALC -.-> RUNPIF
    RUNPIF --> PIFS
    PIFS --> TRANSCAL
    TRANSRAW --> TRANSCAL
    TRANSCAL --> TRANS

    %% ---------- microsim ----------
    MSIM["microsim_model_vectorized_all_scens.R<br/>(+ _v2 HPC, _vertorized, _v2, microsim_model.R)"]
    RUNHM[run_health_model.R]
    PARQUET[(state_trans-*.parquet /<br/>all_data_*.parquet)]

    PPRR --> MSIM
    PREVID --> MSIM
    BASEPREV --> MSIM
    TRANS --> MSIM
    MODRISK --> MSIM
    MSF -.-> RUNHM
    PPRR --> RUNHM
    MSIM --> PARQUET
    RUNHM --> PARQUET

    %% ---------- post-processing ----------
    PROCALL[process_all_data.R]
    ANALYSIS[analysis_results.R]
    AGESTD[age_std.R]
    SUMCODE[summary_code.R]
    DEATHS[deaths_summary.R]
    COUNTDEAD[count_dead.R]
    LIFEYR[life_years_by_scen.R]
    QS2[("app/data/<br/>precomputed_*.qs2")]
    EXPORTS[(export_*.csv<br/>Y:/HealthImpact/Outputs)]

    PARQUET --> PROCALL
    PARQUET --> ANALYSIS
    PARQUET --> AGESTD
    PARQUET --> SUMCODE
    PARQUET --> COUNTDEAD
    PROCALL --> QS2
    ANALYSIS --> EXPORTS
    DEATHS -.->|needs all_data in env| PARQUET
    LIFEYR -.->|needs alive_data in env| PARQUET

    %% ---------- plots ----------
    PLOTHO[plot_health_outcomes.R]
    PLOTCOMP[plot_comparison.R]
    PLOTDIAB[plot_diabetes_related_causes.R]
    QMD1[health_model_output.qmd]
    QMD2[plot_prevalence.qmd]

    EXPORTS --> PLOTHO
    PARQUET --> PLOTCOMP
    PARQUET --> PLOTDIAB
    PARQUET --> QMD1
    PARQUET --> QMD2

    %% ---------- apps ----------
    SHINYPREP[data_prep_shiny.R]
    TRACKER[(pp_healthDiseaseTracker_YYYY.csv<br/>SILO Java output)]
    APPPQ[(data/{region}_{year}/<br/>all_data.parquet)]
    PREPSPATIAL["prep_data_spatial/*.R<br/>(outside scripts/)"]
    APPSPATIAL[app_spatial/app.R]

    TRACKER --> SHINYPREP
    SHINYPREP --> APPPQ
    PREPSPATIAL --> APPSPATIAL

    %% ---------- pifs_2 ----------
    PIFS2["temporary results/pifs_2.R"]
    PIFCALC -.-> PIFS2
    SILOEXP --> PIFS2
```

**Not connected to anything:** `random_uncertainty_example.R`, `inj_mdl_testing.R`,
`graphs_paper.R`, `exp_gt.R`, `process_trips.R`, `process_exp.R`,
`process_silo_longitudinal_data.R` — all standalone.

---

## 3. Dose–response / RR building blocks

### `dose_response_functions_exposures.R`
Builds the exposure–response lookup tables from published relative risks
(Orellano et al. 2024 for PM mortality, Forastiere et al. 2024 for disease incidence,
etc.) over a piecewise dose grid (0–0.99 by 0.01, 1–9.9 by 0.1, 10–84 by 1),
in ITHIM-R table format. RRs are capped outside each study's exposure range.

- **In:** nothing — RRs are hard-coded from the literature with citations in comments
- **Out:** 14 CSVs in `health/` —
  `all_cause_pm`, `copd_pm`, `ihd_pm`, `stroke_pm`, `lc_pm`,
  `all_cause_no`, `ihd_noise`, `stroke_noise`, `diabates_noise`, `all_cause_noise`,
  `all_cause_ndvi`, `stroke_ndvi`, `depression_ndvi`, `diabetes_ndvi`
- **Feeds:** `prepare_data_microsim.R` and `temp_process_silo_output.R` pick these up
  with `list.files(pattern = "(pm|no|noise|ndvi)\\.csv$")`

### `pm2.5_dose_response.R` · `NO2_dose_response.R` · `noise_dose_response.R` · `ndvi_dose_response.R`
Four function definitions of the same shape: `f(cause, dose)` → per-person RR,
by interpolating the lookup table for that cause. No file I/O; they expect the
lookup tables to already exist as globals.

- **Sourced by:** `functions/process_silo_output_function.R` (lines 68–77) and
  `temp_process_silo_output.R` (lines 23–41)
- ⚠️ `pm2.5_dose_response.R`'s roxygen header says "NO2" — copy-paste leftover, the code is PM

### `process_risk_factors.R`
Cleans the comorbidity / disease-interaction risk table: dashes → underscores in
`outcome`, renames `parkinsons_disease` → `parkinson`. Commented-out blocks would
add `myeloid_leukemia` and `myeloma` rows inheriting generic cancer risks.

- **In:** `jibe health/health/disease risks.csv`
- **Out:** `jibe health/mod_disease_risks.csv`
- **Feeds:** every microsim variant reads `mod_disease_risks.csv`

---

## 4. Population prep — exposures → RRs, baseline disease states

### `prepare_data_microsim.R` — main prep driver
Sources `functions/process_silo_output_function.R` and calls `process_output_silo()`
once per scenario.

- **In:** `health/disease_outcomes_lookup.csv`; `pp_exposure_2021.csv` for the four
  ForPaper scenarios (`1_reference`, `2_safestreet`, `3_green`, `4_both`);
  `health_transitions_manchester_prevalence.csv`; `zoneSystem.csv`;
  all `health/*(pm|no|noise|ndvi).csv`
- **Out:** `manchester/health/processed/prevalence_id.csv`,
  `{ref,safer,green,both}_pp_exposure_RR_2021.csv`
- ⚠️ Also present in `archive/` as a duplicate

### `temp_process_silo_output.R`
Older loop-over-scenarios version of the same job (`for (scen in c("green","both","base","safestreet"))`).
Sources the four dose–response scripts directly instead of going through `functions/`.
Toggled by `FILE_PATH_BELEN`.

- **In:** same as above, per scenario
- **Out:** `{scen}_pp_exposure_RR_2021.csv`, `{scen}_prevalence_id.csv`

### `assign_prevalence.R`
Assigns baseline disease states to each adult (`age > 18`) by drawing against
LAD × age × sex prevalence probabilities (`prob = 1 - exp(-rate)`), then compares
the assigned prevalence to GBD.

- **In:** `pp_rr_2021.csv` (ForPaper reference), `zoneSystem.csv`,
  `health_transitions_manchester_prevalence.csv`, `gbd_processed.csv`
- **Out:** `Y:/HealthImpact/Data/Country/UK/JIBE_health_input_data/base_prevalence_id_clean_230725.csv`;
  PNGs in `images/manchester/prevalence/`

### `assign_prevalence_Melbourne.R`
Same logic, made region-agnostic. `select_synth_pop_file()` opens a `file.choose()`
dialog and regex-parses the study region and scenario out of the path
(`.../{region}/scenOutput/{scenario}/microData/pp_rr_*.csv`), aborting with a clear
message if either can't be determined.

- **In:** user-selected `pp_rr_*.csv` + that region's zone system and prevalence files
- **Out:** prevalence CSV at the derived `output_path`
- The GBD-comparison and plotting sections are commented out

### `process_silo_longitudinal_data.R`
Joins all yearly `pp_rr_YYYY.csv` in a scenario folder into one wide frame,
suffixing every non-`id` column with its year.

- **In:** `pp_rr_*.csv` in `.../03_exposure_and_rr/`, `pp_health_2021_withSport.csv`,
  `hh_2021_old.csv`, `zoneSystem.csv`
- **Out:** `final_df` in memory — nothing written

### `process_exp.R`
Exposure and physical-activity distribution quantiles (5/25/50/75/95th + mean) by
scenario × year, and by gender / LAD / IMD quintile / age group. Replaces the 2021
rows with the scenario-specific 2021 exposure file, and derives
`total_PA = mmetHr_walk + mmetHr_cycle + mmetHr_otherSport`.

- **In:** `scenOutput/normalization_fix_052226/microData/`, `pp_exposure_2021_{scen}_260526.csv`,
  `zoneSystem.csv` (all on `Z:`)
- **Out:** `exp` tibble in memory — nothing written

### `process_trips.R`
Trip-level summaries by scenario, joined to origin and destination LAD + IMD.

- **In:** `temp/trips/{base,both,ss,green,goDutch}/trips.csv`, `zoneSystem.csv`,
  `pp_exposure_2021_base_140725.csv`
- **Out:** tables and plots in memory

---

## 5. Transition rates & PIF calibration

### `run_pif_calc.R`
Runner for `functions/pif_calc.R` — reads a scenario's `pp_rr_<year>.csv`, calls
`calculate_pif()` and writes the PIF table that `transitions_calibration.R` consumes.
Reads only `id`, `age`, `gender`, `zone` and the `rr_*` columns so the ~1 GB input does
not carry ~35 unused SILO columns through `calculate_pif()`'s `pivot_longer`.
Applies the same guards as `transitions_calibration.R` (`imd_decile` present, pooled
`imd_decile = NA` rows present, PIFs not all zero) so a bad table fails at generation
rather than silently leaving `rate == rate_raw`.

- **In:** `{RUN_DIR}/{scenario}/microData/pp_rr_2021.csv`, plus (via `pif_calc.R`)
  `manchester/synPop/sp_2021/zoneSystem.csv` and
  `health_transitions_manchester_prevalence.csv`
- **Out:** `manchester/health/processed/pifs_{scenario}_{RUN_TAG}.csv`
- `Rscript scripts/run_pif_calc.R [scenario ...]`; defaults to `reference`, the only
  one calibration needs. `PIF_SAMPLE_N=50000` runs a smoke test on a subset and writes
  to a `_sample*` filename so a test can never be mistaken for the real table
- ⚠️ `RUN_DIR`/`RUN_TAG` at the top of the script pin the SILO run; bump both together
  when a new run supersedes it, and update `PATHS$pifs` in `transitions_calibration.R`

### `pif_cal.R`
Defines `calculate_pifs_all_exposures(synth_pop_path, out_path, by_lsoa)`:

1. pivots every `rr_*` column long, parsing exposure and outcome out of the column name
2. multiplies exposures within person × outcome (`prod(rr_value)`)
3. applies a comorbidity multiplier from `n_diseases` (1→1.23, 2→1.62 … ≥6→5.14),
   **all-cause mortality only**
4. applies a diabetes-conditional multiplier to CHD (M 2.16 / F 2.82) and
   stroke (M 1.83 / F 2.28)
5. computes PAFs in Levin's continuous form, `1 - 1/mean(RR)`, by `sex_age_group`
   (and `lsoa21cd` if `by_lsoa = TRUE`)

- **In:** a `pp_rr` CSV path
- **Out:** PAF table returned invisibly; written to `out_path` if supplied
- ⚠️ **Never `source()`d by anything.** It also calls `OUTCOMES`, `sex_to_char()` and
  `clean_cause()`, which are defined in `transitions_calibration.R` — so it only runs
  if sourced after that script
- ⚠️ Confusingly similar name to `functions/pif_calc.R`, which is a *different*
  implementation — that is the one the pipeline uses, via `run_pif_calc.R`. Note the
  two also differ in substance: this one uses Levin's `1 - 1/mean(RR)` and does not
  stratify by IMD, whereas `pif_calc.R` uses the summing form `1 - N/sum(RR)` and
  produces the IMD-stratified table calibration requires

### `transitions_calibration.R`
Adjusts raw transition rates by PIF at age × sex × IMD with a pooled fallback, then
plots calibrated vs raw rates per cause. The header documents a 2026-05 fix: section 4
(incidence) was joining on `LAD22CD`, but incidence `location_code` is reported at
LSOA11 (`E01…`), which made every `LSOA21CD` NA after the 2021 match. Now joined on
`LSOA11CD` with the same equal-split apportionment used for mortality.

- **In:** `pifs_baseline_150526.csv` (must carry an `imd_decile` column — the script
  `stop()`s otherwise), `lsoa_2011_to_lsoa_2021.csv`,
  `health_transitions_manchester_raw.csv`, `zoneSystem.csv`
- **Out:** `images/manchester/pifcal_*.png` and `pifcal_imd_*.png`;
  PIF-by-IMD summary CSV; calibrated transitions CSV
- Helpers defined here and reused elsewhere: `clean_cause()`, `sex_to_char()`,
  `sex_to_num()`, `add_age_groups()`, `repeat_95_100()` (copies the 90–95 PIF to 95–100)

---

## 6. The microsimulation

All five variants read the same five inputs and write a partitioned parquet named
`…state_trans-n.c-{cycles}-n.i-{people}-n.d-19.parquet`:

| Input | Purpose |
|---|---|
| `{scen}_pp_exposure_RR_2021.csv` | synthetic population with exposures + RRs |
| `health_transitions_manchester*.csv` | incidence / mortality transition rates |
| `prevalence_id.csv` / `base_prevalence_id_clean_*.csv` | baseline disease states |
| `zoneSystem.csv` | zone → LSOA → LAD → IMD lookup |
| `mod_disease_risks.csv` | comorbidity / disease-interaction RRs |

| Script | Distinguishing feature | Key settings |
|---|---|---|
| `microsim_model.R` | Earliest. Loop-based, `future.apply`, absolute `sample_size` | `sample_size = 10000`, `n.c = 2`, `DISEASE_RISK = FALSE` |
| `microsim_model_vertorized.R` | First vectorised rewrite, single scenario | `sample_prop = 0.001`, `n.c = 50`, `DISEASE_RISK = TRUE` |
| `microsim_model_v2.R` | DuckDB + `dbplyr`; joins `hh_2021.csv` / `dd_2021.csv` to attach zones | `sample_size = 1000` |
| **`microsim_model_vectorized_all_scens.R`** | **Current working version.** Scenario loop, `data.table` + `stringi`, `INJURY_RISK` toggle (reads `sev*` columns + `age_gender_rr.csv`), `DIABETES_INTER_CHD`, three switchable path roots | `sample_prop = 0.011`, `n.c = 5`, `INJURY_RISK = FALSE`, `DIABETES_INTER_CHD = TRUE` |
| `microsim_model_vectorized_all_scens_v2.R` | HPC version: scenario from `commandArgs()`, `SLURM_CPUS_PER_TASK` cores, multicore/multisession fallback | `sample_prop = 1e-9`, `n.c = 2`, `DISEASE_RISK = TRUE` |
| `run_health_model.R` | Thin driver — sources `functions/micro_sim_function.R`, auto-detects `base_path` from three candidates, runs all four scenarios | `sample_prop = 0.1`, `n.c = 30` |

⚠️ In `microsim_model_vectorized_all_scens_v2.R`, `SCEN_SHORT_NAME` is read from
`commandArgs()` at line 26 and then **hard-overwritten to `"base"` at line 42** — the
CLI argument is silently ignored. `sample_prop` is also left at `1e-9`.

⚠️ Path switching is done with booleans (`FILE_PATH_BELEN`, `FILE_PATH_HPC`) rather
than a config file; each variant has its own copy of the branching.

⚠️ `microsim_model.R`, `_v2`, `_vertorized`, `_vectorized_all_scens` and
`run_health_model.R` are all duplicated in `archive/`.

---

## 7. Output post-processing

### `process_all_data.R` — the heavyweight
DuckDB view over the partitioned parquet (`read_parquet('**/*.parquet', hive_partitioning = true)`),
with an optional one-off robocopy of the dataset from the network share to a local
drive (`COPY_FROM_SOURCE`), byte-count verified. Two regroupings applied throughout:

- the 10 GM districts → **4 area groups** (`City core`, `East`, `South`, `West/North-west`),
  reusing the column name `ladnm`
- IMD **deciles → quintiles**, reusing the column name `imd10`

Both are documented in the header, and an unmapped district raises a `stop()` rather
than silently dropping through as `NA`.

- **In:** `all_data_220726.parquet`, `zoneSystem.csv`
- **Out:** `app/data/precomputed_100%V6.qs2` (via `qs2::qs_save`)

### `analysis_results.R`
Life years, healthy years, death differences, incidence, and age-standardised rates,
plus CSV exports and plots. 5-year age groups to 100+.

- **In:** `all_data_190825.parquet`, `zoneSystem.csv`, `SCALING` (defaults to 5 — for a 20% sample)
- **Out:** CSVs and plots under `Y:/HealthImpact/Outputs/190825`

### `age_std.R`
Age-standardisation working script — reference population weights from the baseline
cohort, crude vs standardised death rates. Most of the file is commented-out
exploration; the live section computes raw incidence and plots transition rates for
depression and coronary causes.

- **In:** `temp/*.parquet`, `health_transitions_manchester_250725.csv`
- **Out:** plots only

### `summary_code.R`
Incidence counts → per-capita → per-100k by cycle × scenario, differenced against
reference. Includes a note that `dplyr::n()` is preferred over `n_distinct(id)` for speed.

- **In:** `temp/all_data.parquet`
- **Out:** tables and plots in memory

### `deaths_summary.R`
`calculate_deaths()`, `calculate_alive()` and newborn counts by cycle and scenario,
with a scaling factor, plus averted deaths vs reference.

- **In:** ⚠️ expects `all_data` and `alive_data` to already exist in the environment
- **Out:** printed tables

### `life_years_by_scen.R`
Alive-count differences vs reference, standardised with ESP2013 weights collapsed to
5 broad age groups.

- **In:** ⚠️ expects `alive_data` in the environment
- ⚠️ Line 46 starts with a bare `|>` — **the file will not parse as-is**

### `count_dead.R`
Stability test: which ids die in which scenario, ids dead in *all* scenarios
(`filter(n() == 2)`), median age at first and last appearance of each cause.

- **In:** `temp/130526_stability_test.parquet`
- **Out:** plots and comparison tables

### `process_output.R`
4-line stub — opens one reference parquet, does nothing with it.

### `inj_mdl_testing.R`
Injury-model sanity check: walking casualties and fatalities per scenario, using
`severeFatalInjuryWalk × RR × mode-share correction`. The correction factors are
hard-coded per scenario (base 0.741, ss 0.734, green 0.721, both 0.714).

- **In:** `pp_exposure_2021_{base,safeStreet,both,green}_*.csv`, `age_gender_rr.csv`
- **Out:** printed casualty / fatality / injury totals

### `graphs_paper.R`
Distribution summaries (5/25/50/75/95th percentiles) of every `rr_*` column, by scenario.

- **In:** `pp_rr_2021.csv` × 4 from `Y:/…/manchester/scenOutput/`
- **Out:** `rr_summary_by_scenario.csv`

---

## 8. Plots & reports

| Script | Does | In | Out |
|---|---|---|---|
| `plot_health_outcomes.R` | Presentation-ready 8×8in PNGs at dpi 200 (ASR by disease, ASR by IMD quintile, average onset ages). Header lists the export files that still need a row-label key before they can be plotted | `export_age_standardised_rates_*_ASR_diseases.csv`, `*_ASR_disease_IMD.csv`, `export_average_onset_ages_*.csv` | PNGs in `health_plots/` |
| `plot_comparison.R` | `get_summary()` over the microsim parquet joined to the synth pop; scenario comparison by LAD and age group | `{scen}_dis_inter_state_trans-*.parquet`, `{scen}_pp_exposure_RR_2021.csv`, `zoneSystem.csv` | plots |
| `plot_diabetes_related_causes.R` | Same shape, focused on diabetes-linked causes | as above | plots |
| `plot_prevalence.qmd` | Quarto: incidence and prevalence by LAD | `cyc_pp_exposure_RR_2021.csv`, `state_trans-*.parquet`, `zoneSystem.csv` | HTML |
| `health_model_output.qmd` | Quarto: disease/cause frequency per year by local authority, plotly + bslib cards | `ref_pp_exposure_RR_2021.csv`, `ref_exp_dis_inter_off_state_trans-*.parquet`, `zoneSystem.csv` | self-contained HTML |
| `exp_gt.R` | `gt` summary tables of exposure and PA quantiles by group | `050526_synthdata.parquet` (from the sibling `manchester-background-pa` repo) | gt tables |
| `random_uncertainty_example.R` | Standalone teaching example — stochastic vs parameter vs combined uncertainty over 100 runs | none (simulated) | boxplot |

Scenario colour scheme used in `plot_health_outcomes.R`:
Reference `#666666`, Go Dutch `#1b9e77`, Green `#66a61e`, Safer Streets `#7570b3`.

---

## 9. Shiny / app data prep

### `data_prep_shiny.R` — region-agnostic app feed
`tcltk::tk_choose.dir()` picks a SILO study-region folder, then the script branches on
the folder name — **Manchester**, **Melbourne** or **Brunswick** — each with its own
zone ID (`oaID` vs `SA1_7DIG16`), final year, region IDs and exposure population file.
`get_summary()` reads the health disease tracker, renames year columns to `c0, c1, …`
and returns long data.

- **In:** `{region}/input/zoneSystem.csv`,
  `{region}/scenOutput/{scen}/{microdata}/pp_healthDiseaseTracker_{year}.csv`,
  an exposure population CSV (must be supplied — the function `stop()`s otherwise)
- **Out:** `data/{region}_{year}_{partition_cols}/all_data.parquet`, partitioned by
  `scen` + the finest region ID, plus a copy of `zoneSystem.csv` alongside it
- Melbourne branch notes that `pp_exposure_2018_base.csv` does not exist yet;
  Brunswick is a short-run single-suburb proof of concept (`fyear = 2030`)

### `exposures-shinyd.R`
Exposure explorer Shiny app. The data-prep half (lines 1–63) is commented out — it now
reads a pre-built file.

- **In:** `manchester/health/processed/exposure.csv`
- **Out:** Shiny app

### Note on `app_spatial/`
The spatial Shiny app does **not** read anything from `scripts/`. Its `.rds` inputs —
`exposure_medians_by_lsoa.rds`, `lsoa_profile.rds`, `lad_profile.rds`,
`lad_metrics_by_scenario.rds`, `lad_metrics_by_gender.rds`, `gm_metrics_by_scenario.rds`,
`gm_metrics_by_gender.rds`, `lad_imd_metric.rds`, `gm_lsoa_boundaries.rds`,
`gm_lad_boundaries.rds` — are built by a separate top-level folder, `prep_data_spatial/`
(`01_preprocess_medians.R`, `01b_demographics.R`, `01c_lad_imd_metric.R`, `01d_lad_metrics.R`).

---

## 10. `scripts/test/` — input construction & validation

### `health_data_Manchester.R`
GBD 2021 incidence, prevalence and mortality for the 10 GM districts. Interpolates
5-year age groups to single years and matches disease names to the Cambridge PA
meta-analysis.

- **In:** 8 GBD extracts (`IHME-GBD_2021_*.csv`, `parkinsons1.csv`, `parkinsons3.csv`),
  `lsoa_to_msoa.csv`; sources `docs/functions/interpolation.R`
- **Out:** `manchester_diseases_lad.RDS` + `.csv`, one plot per disease

### `mortality_data_england.R`
ONS deaths, population, national life tables and IMD 2019 → LSOA-level mortality.
Data sources documented with URLs in the header.

- **In:** `deaths_england.csv`, `population_england.csv`, `lsoa_to_msoa.csv`,
  `life_tables_20172019.csv`, `imd2019lsoa.csv`
- **Out:** in-memory

### `mortality_data_england_v2.R`
Reworked version: collapses `under 1` + `01 to 04` into `00 to 04`, uses the 2024
postcode lookup (`PCD_OA21_LSOA21_MSOA21_LAD_AUG24_UK_LU.csv`), adds the European
standard population.

- **Out:** `manchester/health/processed/manchester_mortality_lsoa.RDS`

### `prevalence_checking.R`
Age-standardises modelled baseline prevalence using both the European standard
population and the WHO world standard (the one GBD uses), and compares to GBD.

- **In:** `synth_pop_prev_2021.csv`, `european_standard_population_by_sex.csv`
- **Out:** `prevalence_compare.csv`, PNGs in `images/manchester/prevalence/`

### `validation_dead.R`
Validates modelled deaths against ONS 2018 deaths by LSOA.

- **In:** `DeathsbyLSOAmidyear11to21.xlsx` (sheets 2 and 3, males/females), `lsoa_2011.csv`
- **Out:** comparison tables

### `add_imd_to_transitions.R`
Joins transitions to IMD 2019 deciles, aggregates to age × sex × cause × decile,
one plot per cause. The header documents two caveats worth keeping in mind:

1. input rates are constant within each LAD, so aggregating by IMD decile reflects
   *which LADs supply more LSOAs to which deciles*, not within-neighbourhood variation
2. ~3.9% of LSOA codes in the transitions file are LSOA 2021 codes that didn't exist
   in 2011, get no IMD decile, and are dropped — the match rate is reported at runtime

- **In:** `health_transitions_manchester_05122025.csv`, `deprivation.csv`
- **Out:** `data/health_transitions_by_imd.csv`, `plots/transitions_by_imd/*.png`

### `check_transitions.R`
QA of depression and all-cause mortality rates (`rate` vs `rate_raw`) as interactive
plotly charts, plus a toy transition simulation (1000 people, 5% per cycle, 50 cycles).

- **In:** `health_transitions_manchester_240725.csv`

### `summary_analysis_belen.R`
Longitudinal RR checks across 4 scenarios × 4 years (2021, 2026, 2031, 2051).

- **In:** `microData_{scen}_5p_300625/microData/pp_rr_{year}.csv`, `inc_but_death_grp.csv`
- **Out:** summary tables

---

## 11. `scripts/temporary results/`

### `pifs_2.R`
Sources `functions/assing_rrs.R` and `functions/pif_calc.R`. Computes PIFs by sex for
all four scenarios, then a comparative risk assessment of the disease burden using ONS
2018 deaths.

- **In:** `pp_rr_2021.csv` × 4 (ForPaper), `pp_exposure_2021.csv` × 2,
  `DeathsbyLSOAmidyear11to21.xlsx`, `health/all_cause_pm.csv`
- **Out:** `pif_{reference,safestreet,green,both}_sex.csv`, `cra_age_sex.csv`,
  PNGs per cause × sex
- ⚠️ Stale: its inputs are `manchester/simulationResults/ForPaper/…` from an old run,
  and its plotting half groups by `cause`/`sex`, which the current `calculate_pif()`
  no longer returns (it returns `outcome` × `sex_age_group` × `imd_decile`). Use
  `run_pif_calc.R` to produce PIFs; keep this only for the CRA section

---

## 12. Shared input files

Files read by many scripts, and where they come from:

| File | Produced by | Read by |
|---|---|---|
| `zoneSystem.csv` | SILO / synthetic population (external) | almost everything — zone → LSOA → LAD → IMD lookup |
| `pp_exposure_2021_*.csv` | SILO Java model (external) | prep scripts, injury testing, exposure summaries |
| `pp_rr_2021.csv` | SILO exposure-and-RR step (external) | `run_pif_calc.R` (PIFs), prevalence assignment, RR graphs |
| `pifs_{scenario}_{run}.csv` | `run_pif_calc.R` | `transitions_calibration.R` |
| `{scen}_pp_exposure_RR_2021.csv` | `prepare_data_microsim.R` / `temp_process_silo_output.R` | all microsim variants, plot scripts |
| `health_transitions_manchester*.csv` | `transitions_calibration.R` (+ external GBD pipeline) | all microsim variants, transition QA scripts |
| `prevalence_id.csv` / `base_prevalence_id_clean_*.csv` | `prepare_data_microsim.R` / `assign_prevalence.R` | all microsim variants |
| `mod_disease_risks.csv` | `process_risk_factors.R` | all microsim variants |
| `health/*(pm\|no\|noise\|ndvi).csv` | `dose_response_functions_exposures.R` | dose–response functions, prep scripts |
| `state_trans-*.parquet` / `all_data_*.parquet` | the microsim | all post-processing and plotting |

---

## 13. Cross-cutting observations

1. **Five microsim versions coexist.** Four of them are *also* duplicated in `archive/`
   (`microsim_model.R`, `_v2`, `_vertorized`, `_vectorized_all_scens`, plus
   `run_health_model.R` and `prepare_data_microsim.R`). Only
   `microsim_model_vectorized_all_scens.R` looks actively maintained.

2. **Paths are hard-coded per machine.** At least six distinct roots appear across the
   folder: `/media/ali/Expansion/…`, `Y:/`, `Z:/`, `X:/`, `C:/jibe_data/`, and
   OneDrive paths — plus `FILE_PATH_BELEN` / `FILE_PATH_HPC` booleans repeated in each
   script. Nothing reads a shared config file.

3. **Two divergent prep paths produce the same output:** `prepare_data_microsim.R`
   (via `functions/process_silo_output_function.R`) and `temp_process_silo_output.R`
   (self-contained scenario loop).

4. **Filename dates are the version control.** `health_transitions_manchester_{240725,
   250725, 04082025, 05122025}.csv`, `pp_exposure_2021_base_140725.csv`,
   `base_prevalence_id_clean_230725.csv`, `precomputed_100%V6.qs2`. Different scripts
   point at different vintages of the same logical file.

5. **Several files are environment-dependent fragments, not runnable scripts:**
   `deaths_summary.R`, `life_years_by_scen.R` (also has a parse error at line 46),
   `process_output.R`.

6. **Name collision:** `scripts/pif_cal.R` and `functions/pif_calc.R` are different
   implementations of PIF calculation. The first is unused and depends on helpers from
   `transitions_calibration.R`; the second is the one the pipeline uses, run by
   `run_pif_calc.R`.

7. **`sample_prop` / `n.c` are left at debug values** in several microsim variants
   (`1e-9`, `n.c = 2`) — check before running.
