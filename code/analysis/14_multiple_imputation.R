# Multiple-imputation sensitivity analysis (m = 20 chained-equation datasets, 10 iterations).
# Body-mass index, smoking, income-to-poverty ratio and education are imputed by predictive mean
# matching. Spline basis columns are not imputed directly; they are recomputed from the imputed
# body-mass index with the fixed knots of the complete-case analysis (passive imputation).
# Output: model_mi.csv

source("code/00_setup.R")
suppressPackageStartupMessages({
  library(mice)
  library(mitools)
})
cohort <- read_cohort()
# Design variables are included as predictors but are not imputed.
imputation_variables <- unique(c(
  "ftime_years", "death_allcause", "uacr_cat",
  base_vars(c(model_terms$M3_socioeconomic, "dyslipidemia_main")),
  "wt_pooled", "strata", "psu"
))
imputation_data <- cohort[, imputation_variables]
na_fit <- survfit(Surv(ftime_years, death_allcause) ~ 1, data = cohort)
imputation_data$nelson_aalen <- approx(
  na_fit$time, na_fit$cumhaz, xout = cohort$ftime_years, rule = 2
)$y

methods <- mice::make.method(imputation_data)
methods[c("ftime_years", "death_allcause", "uacr_cat", "age", "sex_female",
          "race_eth", "cycle", "dm_main", "bp_stage", "egfr",
          "dyslipidemia_main", "wt_pooled", "strata", "psu",
          "nelson_aalen")] <- ""
predictors <- mice::make.predictorMatrix(imputation_data)
diag(predictors) <- 0
predictors[, c("psu", "strata")] <- 1

imputations <- mice(
  imputation_data,
  m = 20,
  maxit = 10,
  method = methods,
  predictorMatrix = predictors,
  seed = 20260629,
  printFlag = FALSE
)

knot_table <- read.csv(file.path(paths$tables, "spline_knots.csv"))
knots <- setNames(lapply(spline_vars, function(v) as.numeric(knot_table[knot_table$variable == v, -1])),
                  spline_vars)

pool_model <- function(model) {
  fits <- vector("list", imputations$m)
  for (i in seq_len(imputations$m)) {
    completed <- complete(imputations, i)
    completed$psu <- cohort$psu
    completed$strata <- cohort$strata
    completed$wt_pooled <- cohort$wt_pooled
    for (v in spline_vars) {
      basis <- rcs_basis(completed[[v]], knots[[v]])
      completed[[nl(v)[1]]] <- basis[, 1]
      completed[[nl(v)[2]]] <- basis[, 2]
    }
    fit_design <- make_design(completed)
    fits[[i]] <- svycoxph(model_formula(model), design = fit_design)
  }
  pooled <- MIcombine(
    results = lapply(fits, coef),
    variances = lapply(fits, vcov)
  )
  idx <- grep("^uacr_cat", names(coef(pooled)))
  estimate <- coef(pooled)[idx]
  variance <- diag(vcov(pooled))[idx]
  df <- pooled$df[idx]
  critical <- qt(0.975, df = df)
  p_value <- 2 * pt(-abs(estimate / sqrt(variance)), df = df)
  data.frame(
    analysis = "Multiple imputation",
    model = model,
    N = nrow(cohort),
    events = sum(cohort$death_allcause),
    lowgrade = fmt_ci(exp(estimate[1]),
                         exp(estimate[1] - critical[1] * sqrt(variance[1])),
                         exp(estimate[1] + critical[1] * sqrt(variance[1]))),
    lowgrade_p = fmt_p(p_value[1]),
    albuminuria = fmt_ci(exp(estimate[2]),
                        exp(estimate[2] - critical[2] * sqrt(variance[2])),
                        exp(estimate[2] + critical[2] * sqrt(variance[2]))),
    albuminuria_p = fmt_p(p_value[2]),
    stringsAsFactors = FALSE
  )
}

mi_results <- do.call(rbind, lapply(c("M3", "M3_socioeconomic"), pool_model))
write.csv(mi_results, file.path(paths$tables, "model_mi.csv"),
          row.names = FALSE)

