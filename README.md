# Low-grade UACR elevation and mortality across blood-pressure and treatment states (NHANES 1999-2018)

Analysis code, raw data and analytic dataset for a study of the urinary albumin-to-creatinine ratio
(UACR) and mortality in US adults aged 30 years or older with eGFR of at least
60 mL/min/1.73 m2 and no self-reported major cardiovascular disease.

Paper: *(citation and DOI to be added on acceptance)*

The analytic cohort has 29,990 participants and 3,446 deaths. Median follow-up is 9.25
years (maximum 20.75). The code here produces every table and figure in the paper and
supplement. Run `Rscript run_all.R` from this directory to reproduce them.

The version submitted with the original manuscript is tagged `v1.0.0`.

## Data sources

Both sources are public and were used unmodified.

- NHANES 1999-2000 through 2017-2018 public-use files: https://wwwn.cdc.gov/nchs/nhanes/
- NHANES 2019 public-use Linked Mortality Files:
  https://www.cdc.gov/nchs/data-linkage/mortality-public.htm

The 155 NHANES `.xpt` files and 10 mortality `.dat` files used in the analysis are stored
unmodified in `data/raw/` (about 350 MB), as downloaded from CDC on 6 December 2026.
`code/01_download_nhanes.R` downloads any that are missing.

## Analytic dataset

`data/analytic/nhanes_uacr_analytic_cohort.csv` is the analysed cohort: one row per
participant (29,990 rows), with the calibrated laboratory values, derived variables,
survey design variables, weights and mortality outcomes. Categories are written out in
words. `data/analytic/data_dictionary.csv` describes each column, its units and the NHANES
source variable. `seqn` links each row to the public NHANES files.

The analysis scripts read `data/analytic/cohort.rds`, which `code/03_derive_cohort.R`
builds from the raw files; `code/04_export_analytic_dataset.R` writes the CSV from it.

## Laboratory calibration

Corrections follow the NHANES laboratory documentation and are applied in
`code/03_derive_cohort.R` before eGFR and UACR are calculated.

| Measure | Cycles | Correction |
|---|---|---|
| Serum creatinine | 1999-2000 | Standardized = 0.147 + 1.013 x reported (LAB18) |
| Serum creatinine | 2005-2006 | Standardized = -0.016 + 0.978 x reported (BIOPRO_D) |
| Serum creatinine | 2001-2002, 2003-2004, 2007-2018 | None required |
| Urine creatinine | 1999-2006 | Piecewise square-root equations aligning the Jaffe method with the enzymatic method (ALB_CR_E documentation) |
| Urine albumin | All cycles | None; the same fluorescent immunoassay was used throughout |

eGFR uses the race-free CKD-EPI 2021 creatinine equation (`code/helpers/ckdepi_2021.R`).

Version 2.0.0 adds the 2005-2006 serum creatinine correction, which was missing from version 1.
The correction raised the 2005-2006 mean eGFR from 91.9 to 94.3 mL/min/1.73 m2 and added 39
participants from that cycle (29,951 to 29,990).

## Requirements

R 4.5.3 under a UTF-8 locale, with survey 4.5, survival 3.8-12, mice 3.20.0, mitools 2.4,
MASS 7.3-66, Hmisc 5.3-0, dplyr 1.2.1, haven 2.5.5, ggplot2 4.0.3, ragg 1.5.2, scales 1.4.0
and cowplot 1.2.0. The full session record is in `environment/sessionInfo.txt`.
`code/00_setup.R` stops with a list of any missing packages.

## Layout

```
run_all.R                 runs the whole pipeline in order
code/00_setup.R           packages, paths, survey design, model covariate sets, helpers
code/01_download_nhanes.R downloads missing raw files from CDC
code/02_read_nhanes.R     reads the raw files into data/analytic/*.rds
code/03_derive_cohort.R   calibration, derived variables, eligibility, spline bases
code/04_export_analytic_dataset.R  writes the analytic cohort as CSV with a data dictionary
code/analysis/            one script per analysis (10-32), each writing results/tables/*.csv
code/figures/             one script per figure, writing results/figures/*.pdf|png|tiff
code/helpers/             CKD-EPI 2021 equation
code/99_verify_outputs.R  recomputes the headline estimates and checks them
data/raw/                 raw NHANES (.xpt) and linked mortality (.dat) files from CDC
data/analytic/            analytic cohort CSV and data dictionary (the .rds files are rebuilt)
results/tables/           result CSVs
results/figures/          figures
environment/              sessionInfo.txt from the last full run
```

## Models

All models are survey-weighted Cox models (`survey::svycoxph`) using the NHANES strata,
primary sampling units and 20-year pooled examination weights. Follow-up runs from the
examination to death or 31 December 2019.

- Model 1: UACR category only.
- Model 2: adds age, sex, race and ethnicity, and survey cycle.
- Model 3 (primary): adds body-mass index, smoking status, diabetes, blood-pressure and
  treatment category, and eGFR.

Age, body-mass index and eGFR enter Models 2 and 3 as restricted cubic splines with four
knots at the 5th, 35th, 65th and 95th percentiles (`results/tables/spline_knots.csv`).
The linear specification (version 1) is kept as a sensitivity analysis (`M3_linear`).

## Where each result comes from

| Paper item | Script | Output |
|---|---|---|
| Figure 1, study flow | `code/03_derive_cohort.R`, `code/figures/fig1_cohort_flow.R` | `cohort_flow.csv`, `Figure_1` |
| Table 1, baseline characteristics | `code/analysis/10_table1_baseline.R` | `table1_baseline.csv` |
| Table 2, all-cause mortality, Models 1-3 | `code/analysis/11_models_allcause.R` | `models_allcause.csv` |
| Table 2, heart-disease mortality, Models 1-3 | `code/analysis/12_models_heart_disease.R` | `models_heart_disease.csv`, `heart_disease_socioeconomic.csv` |
| Figure 2, joint BP-UACR risk | `code/analysis/15_joint_bp_uacr.R`, `code/figures/fig2_joint_bp_uacr_heatmap.R` | `joint_18_cells.csv`, `Figure_2` |
| Figure 3, within-BP differences | `code/analysis/15_joint_bp_uacr.R`, `code/figures/fig3_within_bp_differences.R` | `within_bp_contrasts.csv`, `bp_uacr_interaction_test.csv`, `Figure_3` |
| Figure 4 and Figure S5, continuous UACR | `code/analysis/18_continuous_uacr_spline.R`, `code/figures/fig4_continuous_uacr.R` | `continuous_uacr_spline.csv`, `uacr_spline_curve.csv`, `Figure_4`, `Figure_S5` |
| Figure 5 and Figure S4, subgroups | `code/figures/fig5_subgroups_lowgrade.R`, `code/figures/figS4_subgroups_albuminuria.R` | `subgroups_lowgrade.csv`, `subgroups_albuminuria.csv` |
| Figure S1, UACR prevalence by BP state | `code/figures/figS1_uacr_prevalence_by_bp.R` | `uacr_prevalence_by_bp.csv` |
| Figures S2-S3, 2-year landmark | `code/figures/figS2_landmark_overall.R`, `code/figures/figS3_landmark_by_bp.R` | `landmark_by_bp.csv` |
| Missing data, dyslipidemia and socioeconomic adjustment | `13_model_extensions_missing_data.R` | `model_extensions.csv`, `missingness_by_group.csv`, `missingness_ses_comparison.csv` |
| Multiple imputation (m = 20) | `14_multiple_imputation.R` | `model_mi.csv` |
| Incidence and standardized 5- and 10-year risk | `16_incidence.R`, `17_standardized_risk_by_uacr.R` | `incidence_by_uacr.csv`, `standardized_risk_by_uacr.csv` |
| Knot placement and low-range UACR categories | `19_knot_sensitivity.R`, `20_low_range_categories.R` | `knot_sensitivity.csv`, `low_range_uacr_categories.csv` |
| Sensitivity analyses and eGFR strata | `21_sensitivity_analyses.R`, `22_egfr_strata.R` | `sensitivity_analyses.csv`, `egfr_strata.csv` |
| Fasting subsample with lipids | `23_fasting_subsample.R` | `fasting_subsample.csv`, `fasting_subsample_weights_check.csv` |
| E-values | `24_evalues.R` | `evalues.csv` |
| Proportional hazards | `25_proportional_hazards.R`, `26_ph_stratified_sensitivity.R` | `ph_diagnostics.csv`, `ph_stratified_sensitivity.csv` |
| Heart-disease competing risk (cause-specific and Fine-Gray) | `27_heart_disease_competing_risk.R` | `heart_disease_competing_risk.csv` |
| Heart-disease endpoint, 1999-2014 cycles | `28_heart_disease_endpoint_1999_2014.R` | `heart_disease_endpoint_1999_2014.csv` |
| Discrimination and reclassification | `29_discrimination.R` | `discrimination.csv`, `prediction_metrics.csv`, `reclassification.csv`, `prediction_jackknife_replicates.csv` |
| C-reactive protein | `30_crp_associations.R`, `31_crp_mortality.R` | `crp_uacr_associations.csv`, `crp_adjusted_mortality.csv` |
| Covariate functional form | `32_covariate_functional_form.R` | `functional_form_tests.csv`, `functional_form_hr.csv` |

In the result tables, `lowgrade` refers to the 10-29 mg/g UACR category and
`albuminuria` to 30 mg/g or higher; the reference category is below 10 mg/g.

## Running it

From the repository root:

```
Rscript run_all.R
Rscript code/99_verify_outputs.R
```

The raw files are already in `data/raw/`. Multiple imputation is the slowest step (about 20
minutes on an 8-core laptop) and prints nothing while it runs. The jackknife confidence
intervals in the joint-category and discrimination analyses also take several minutes.
Once `data/analytic/cohort.rds` exists, each script in `code/analysis/` and
`code/figures/` can also be run on its own, for example:

```
Rscript code/analysis/11_models_allcause.R
```

Two independent full runs from the raw files produced byte-identical result tables and
figures.

## Disclaimer

The analyses, interpretations and conclusions are the authors' own and do not
necessarily represent the views of the National Center for Health Statistics.

## License

The code is MIT licensed. The NHANES source data are public-domain US Government works.
Please cite the paper if you use any of this.
