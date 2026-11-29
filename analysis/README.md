# Analysis workflow

Scripts in this folder reproduce the analyses, figures and supplementary tables of *Pollution inequity and social vulnerability in Baltimore, Maryland*. Run everything from the repository root.

## Workflow

| Script | What it does | Main outputs (`analysis/outputs/`) |
|---|---|---|
| `00_setup.R` | Packages, paths, private site key, study constants (sourced by every script) | – |
| `01_calibration.R` | Hourly co-location data from SERC; training-data QC (sensor range, reference-fault weeks); Stage 1 Random Forest (primary) and linear (sensitivity) PM2.5 calibrations; Stage 2 unit-specific corrections, kept only where leave-one-day-out error improves; validation on independent field units and week-blocked validation | `calibration_*.csv` |
| `02_site_days.R` | Original site assignments (SVI, SVI tertiles, HOLC grades) and covariates (FEMA NRI population density, zoning); dual-channel failure detection; T = RH = 0 read-failure codes; hourly calibration (each calibration applied once, to raw hourly PM); local-day aggregation; time-matched network comparison | `qc_*.csv`, `figdata_*.csv` |
| `03_models.R` | Two-stage site-level models: full-period, seasonal and monthly SVI associations; HOLC differences for PM2.5, PM10 and temperature; Holm adjustments; leave-one-site-out, calibration, QC and zoning sensitivity analyses; sequential HOLC comparison and read-failure check | `model_*.csv`, `sensitivity/` |
| `04_results_tables.R` | Comprehensive results table, sensitivity summaries, model rank and leverage, AQI categories, calibration and network summaries | `results_comprehensive.csv`, `sensitivity_*.csv`, `aqi_*.csv` |
| `05_figures.R` | Figures 3-5 and Supplementary Figures 1, 2 and 6-9 (reads only `analysis/outputs/`) | `analysis/figures/` |
| `07_purpleair_context.R` | Supplementary Figures 4 and 5 (PurpleAir Grade A and B sensors as context; needs the PurpleAir files in `DATA_DIR/purple_air_data`, not tracked) | `analysis/figures/supplementary/`, `analysis/outputs/purpleair_context_*.csv` |
| `06_tables_docx.py` | Supplementary Data Tables 3-11 as an editable Word file | `analysis/tables/manuscript_tables.docx` |
| `model_functions.R` | Stage A / Stage B model functions shared by 03 and 04 | – |
| `run_all.R` | Runs the workflow in order and records `sessionInfo.txt` | – |

PM2.5 is calibrated with the Random Forest (primary); linear calibration and uncalibrated readings are sensitivity analyses. PM10 has no defensible calibration and is used as sensor-reported values. Random Forests use fixed seeds (`seed = 42`).

## Figures and tables

| Manuscript item | Source |
|---|---|
| Fig. 1 (site map), Fig. 2 (photo) | unchanged; `code/social_vulnerability_map.R` |
| Fig. 3 (SVI associations by month and season) | `05_figures.R` ← `model_periods.csv`, `figdata_svi_iqr.csv` |
| Fig. 4 (HOLC temperature and seasonal differences) | `05_figures.R` ← `figdata_site_days.csv`, `model_periods.csv` |
| Fig. 5 (HOLC distributions, PM2.5 and PM10) | `05_figures.R` ← `figdata_site_days.csv` |
| Supp. Fig. 1 (calibration validation) | `05_figures.R` ← `figdata_calibration_validation_hours.csv`, `figdata_site_days_time_matched.csv` |
| Supp. Fig. 2 (daily concentrations) | `05_figures.R` ← `figdata_site_days.csv`, `figdata_colocation_windows.csv` |
| Supp. Fig. 3 (site map) | unchanged; `code/bmore_paper_analysis_share.Rmd` |
| Supp. Figs. 4, 5 (PurpleAir context) | `07_purpleair_context.R` ← `figdata_site_days.csv` and the archived PurpleAir daily files (uncorrected PM2.5; internal sensor temperature) |
| Supp. Fig. 6 (sensor QC) | `05_figures.R` ← `figdata_qc_*.csv` |
| Supp. Fig. 7 (coverage) | `05_figures.R` ← `figdata_site_days_time_matched.csv` |
| Supp. Figs. 8, 9 (sensitivity, leave-one-site-out) | `05_figures.R` ← `sensitivity_overall.csv`, `sensitivity_seasonal.csv` |
| Supp. Data Tables 1, 2 | unchanged (site and sensor descriptions) |
| Supp. Data Tables 3-11 | `06_tables_docx.py` ← `calibration_*.csv`, `aqi_*.csv`, `results_comprehensive.csv`, `model_*.csv`, `sensitivity_*.csv`, `verification_rank_leverage_df.csv` |

Numbers reported in the text come from `results_comprehensive.csv` unless a table or figure is cited.

## Reproducing the analysis

**From archived outputs (no restricted data needed).** `analysis/outputs/` holds every result table and the anonymized figure data, so figures and tables can be rebuilt directly:

```
Rscript analysis/run_all.R figures
```

**From the original inputs.** Copy `analysis/config_template.R` to `analysis/config.R`, set the three paths, then run:

```
Rscript analysis/run_all.R
```

The full run took about 7 minutes on two CPU cores and needs these restricted inputs:

| Input | Contents |
|---|---|
| `DATA_DIR/bmore_hourly_avg_filtered.csv` | Cleaned hourly network data: `timestamp_hour` (UTC), `site`, both PM channels (`sensor1_/sensor2_pm2.5_ugm3_avg`, `..._pm10_...`), their means, `bme_temp_c_avg`, `bme_humidity_percent_avg` |
| `DATA_DIR/bmore_daily_avg_filtered_backup_est.csv` | Cleaned daily file with the original site assignments (`social_vuln_score`, `social_vuln_category`, `housing_grade`, `land_use_type`, `population_density`, coordinates) and the original daily calibration |
| `SERC_DIR/current_data/AQM_206_AQM_*.dat` | Campbell logger tables of the SERC co-location station (two Arduino units and the Vaisala AQT560) |
| `SERC_DIR/Cal_Stations/<unit>/` | Co-location records of the six field units (unit and Vaisala files) |
| `SITE_KEY` | Private site key: `site` (internal name), `site_id` (Site 1-15), `cal_station_folder`, `tract_original`, `tract_pop2020`, `tract_area_sqmi` (FEMA NRI v1.19.0), `zoning_category` |

The hourly and daily files, co-location records and site key are not distributed because they identify monitoring locations hosted by community partners. Authorized researchers can request them from the corresponding author (Leona Neftaliem, leonan@stanford.edu). Model objects and site-day data with internal labels are written to `analysis/outputs/intermediate/`, which is not tracked.

## Software

R (4.3.3 used) with `data.table`, `lubridate`, `ranger`, `metafor`, `emmeans`, `clubSandwich`, `lme4`, `lmerTest`, `sandwich`, `spdep`, `car`, `Matrix`, `ggplot2`, `patchwork` and `scales`; Python 3 with `python-docx`. Versions used for the published outputs are in `sessionInfo.txt`. Random Forest predictions can differ in the last digits on machines with a different number of CPU threads.
