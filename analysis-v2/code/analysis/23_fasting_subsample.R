# Fasting-subsample sensitivity analysis for diabetes and dyslipidemia.
#
# This analysis uses the least-inclusive NHANES fasting subsample weight.
# For pooled NHANES 1999-2018, the 1999-2002 four-year fasting weight is
# divided by 5 and each 2003-2018 two-year fasting weight is divided by 10.
# Paired models are fit on identical complete-case samples so differences
# isolate the expanded fasting biomarker definitions rather than sample loss.

source("code/00_setup.R")

cohort <- read_cohort()
# Pooled fasting weights (wt_fast_pooled) are created in 03_derive_cohort.R.

# Fasting glucose and triglycerides must be observed. Calculated LDL may be
# missing when triglycerides are high; all such participants in this cohort
# already satisfy the fasting dyslipidemia definition through TG >=200 mg/dL.
fasting_eligible <- with(
  cohort,
  !is.na(wt_fast_pooled) & !is.na(fpg) & !is.na(tg) &
    !is.na(dm_fasting) & !is.na(dyslipidemia_fasting)
)
fasting_cohort <- droplevels(cohort[fasting_eligible, ])

m3_primary_formula <- model_formula("M3")
m3_fasting_formula <- update(
  m3_primary_formula, . ~ . - dm_main + dm_fasting
)
m3d_primary_formula <- update(m3_primary_formula, . ~ . + dyslipidemia_main)
m3d_fasting_formula <- update(
  m3d_primary_formula,
  . ~ . - dm_main - dyslipidemia_main + dm_fasting + dyslipidemia_fasting
)

extract_fit <- function(fit, analysis, comparison_set, diabetes_definition,
                        dyslipidemia_definition) {
  estimates <- extract_uacr(fit)
  model_frame <- model.frame(fit)
  outcome <- model.response(model_frame)
  data.frame(
    analysis = analysis,
    comparison_set = comparison_set,
    diabetes_definition = diabetes_definition,
    dyslipidemia_definition = dyslipidemia_definition,
    N = fit$n,
    events = sum(outcome[, "status"]),
    weighted_population = sum(weights(fit$survey.design, "sampling")),
    lowgrade_HR = estimates$HR[1],
    lowgrade_lower = estimates$lower[1],
    lowgrade_upper = estimates$upper[1],
    lowgrade_p = estimates$p[1],
    albuminuria_HR = estimates$HR[2],
    albuminuria_lower = estimates$lower[2],
    albuminuria_upper = estimates$upper[2],
    albuminuria_p = estimates$p[2],
    stringsAsFactors = FALSE
  )
}

fit_pair <- function(data, primary_formula, fasting_formula, comparison_set,
                     primary_dyslipidemia, fasting_dyslipidemia) {
  required <- unique(c(
    all.vars(primary_formula), all.vars(fasting_formula),
    "wt_fast_pooled", "strata", "psu"
  ))
  # Subpopulation analysis: design built on the full fasting sample, then subset.
  data$in_paired_sample <- complete.cases(data[, required])
  full_design <- make_design(data, weight = "wt_fast_pooled")
  paired_design <- subset(full_design, in_paired_sample)
  primary_fit <- svycoxph(primary_formula, design = paired_design, model = TRUE)
  fasting_fit <- svycoxph(fasting_formula, design = paired_design, model = TRUE)
  rbind(
    extract_fit(
      primary_fit,
      paste0(comparison_set, ": primary definitions"),
      comparison_set,
      "HbA1c, diagnosis, or medication",
      primary_dyslipidemia
    ),
    extract_fit(
      fasting_fit,
      paste0(comparison_set, ": fasting-expanded definitions"),
      comparison_set,
      "Primary definition plus fasting glucose >=126 mg/dL",
      fasting_dyslipidemia
    )
  )
}

m3_results <- fit_pair(
  fasting_cohort,
  m3_primary_formula,
  m3_fasting_formula,
  "Fasting-subsample Model 3",
  "Not included in Model 3",
  "Not included in Model 3"
)
m3d_results <- fit_pair(
  fasting_cohort,
  m3d_primary_formula,
  m3d_fasting_formula,
  "Fasting-subsample Model 3 + dyslipidemia",
  "Medication, total cholesterol, or low HDL",
  paste0(
    "Primary definition plus LDL >=160 mg/dL or ",
    "fasting triglycerides >=200 mg/dL"
  )
)

fasting_results <- rbind(m3_results, m3d_results)
fasting_results$weight <- paste0(
  "WTSAF4YR/5 (1999-2002); WTSAF2YR/10 (2003-2018)"
)
write.csv(
  fasting_results,
  file.path(paths$tables, "fasting_subsample.csv"),
  row.names = FALSE
)

design_audit <- data.frame(
  metric = c(
    "Eligible fasting cohort before model-specific complete cases",
    "All-cause deaths in eligible fasting cohort",
    "Observed PSU-stratum cells",
    "Observed strata",
    "Design degrees of freedom",
    "LDL missing with fasting TG observed",
    "LDL missing and fasting TG >=200 mg/dL"
  ),
  value = c(
    nrow(fasting_cohort),
    sum(fasting_cohort$death_allcause),
    nrow(unique(fasting_cohort[, c("strata", "psu")])),
    length(unique(fasting_cohort$strata)),
    nrow(unique(fasting_cohort[, c("strata", "psu")])) -
      length(unique(fasting_cohort$strata)),
    sum(is.na(fasting_cohort$ldl)),
    sum(is.na(fasting_cohort$ldl) & fasting_cohort$tg >= 200)
  ),
  stringsAsFactors = FALSE
)
write.csv(
  design_audit,
  file.path(paths$tables, "fasting_subsample_weights_check.csv"),
  row.names = FALSE
)
