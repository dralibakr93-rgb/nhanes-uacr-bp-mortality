# Extensions of the primary model and missing data.
#  - Model 3 plus dyslipidemia (same participants as Model 3).
#  - Model 3 refitted in the participants with complete income and education data, then the
#    same participants with income and education added, so that a change in the estimate can
#    be attributed either to the different sample or to the added adjustment.
#  - Model 3 with linear age, body-mass index and eGFR.
#  - Missing covariate data by UACR category and BP-treatment group.
# Outputs: model_extensions.csv, missingness_by_group.csv

source("code/00_setup.R")
cohort <- read_cohort()
outcome_vars <- c("ftime_years", "death_allcause", "uacr_cat", "wt_pooled", "strata", "psu")
cohort$in_m3  <- complete.cases(cohort[, c(outcome_vars, model_terms$M3)])
cohort$in_ses <- complete.cases(cohort[, c(outcome_vars, model_terms$M3_socioeconomic)])
design <- make_design(cohort)

fit_in <- function(sample_flag, terms, label) {
  fit <- svycoxph(model_formula(terms = terms), design = subset(design, get(sample_flag)))
  uacr_row(fit, label)
}
extensions <- rbind(
  fit_in("in_m3",  model_terms$M3, "Model 3 (primary)"),
  fit_in("in_m3",  model_terms$M3_dyslipidemia, "Model 3 + dyslipidemia"),
  fit_in("in_m3",  model_terms$M3_linear, "Model 3 with linear age, BMI and eGFR"),
  fit_in("in_ses", model_terms$M3, "Model 3, participants with complete income and education data"),
  fit_in("in_ses", model_terms$M3_socioeconomic, "Model 3 + income-to-poverty ratio and education, same participants")
)
write.csv(extensions, file.path(paths$tables, "model_extensions.csv"), row.names = FALSE)
print(extensions[, c("analysis", "N", "events", "lowgrade_HR", "lowgrade_lower", "lowgrade_upper",
                     "albuminuria_HR", "albuminuria_lower", "albuminuria_upper")], digits = 3)

## Missing data by group (unweighted counts)
vars <- c("bmi", "smoking", "pir", "educ")
miss_rows <- function(grouping) {
  groups <- if (grouping == "overall") "All participants" else levels(cohort[[grouping]])
  do.call(rbind, lapply(groups, function(g) {
    d <- if (grouping == "overall") cohort else cohort[cohort[[grouping]] == g, ]
    out <- data.frame(grouping = grouping, group = g, N = nrow(d),
                      not_in_model3 = sum(!d$in_m3), not_in_ses_model = sum(!d$in_ses))
    for (v in vars) out[[paste0("missing_", v)]] <- sum(is.na(d[[v]]))
    out
  }))
}
miss <- rbind(miss_rows("overall"), miss_rows("uacr_cat"), miss_rows("bp_stage"))
miss$pct_not_in_model3 <- round(100 * miss$not_in_model3 / miss$N, 1)
miss$pct_not_in_ses_model <- round(100 * miss$not_in_ses_model / miss$N, 1)
write.csv(miss, file.path(paths$tables, "missingness_by_group.csv"), row.names = FALSE)
print(miss)

## Crude mortality and age of participants with and without complete income/education data
cmp <- svyby(~death_allcause + age, ~in_ses, subset(design, in_m3), svymean)
write.csv(as.data.frame(cmp), file.path(paths$tables, "missingness_ses_comparison.csv"), row.names = FALSE)
