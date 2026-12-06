# Functional form of the continuous covariates.
# Design-based Wald tests of the non-linear spline terms for age, body-mass index and eGFR in
# Model 3, and the UACR hazard ratios with spline (primary) versus linear terms, also with
# survey cycle entered as a categorical variable.
# Outputs: functional_form_tests.csv, functional_form_hr.csv

source("code/00_setup.R")
cohort <- read_cohort()
cohort$cycle_f <- factor(cohort$cycle)
d <- cohort[complete.cases(cohort[, c("ftime_years", "death_allcause", "uacr_cat", model_terms$M3)]), ]
design <- make_design(d)

fit_spline <- svycoxph(model_formula("M3"), design = design)
fit_linear <- svycoxph(model_formula("M3_linear"), design = design)
fit_cycle  <- svycoxph(model_formula(terms = sub("^cycle$", "cycle_f", model_terms$M3)), design = design)

tests <- do.call(rbind, lapply(spline_vars, function(v) {
  tt <- regTermTest(fit_spline, as.formula(paste("~", paste(nl(v), collapse = " + "))))
  data.frame(variable = v, numerator_df = tt$df, denominator_df = tt$ddf,
             F = as.numeric(tt$Ftest), p_nonlinearity = as.numeric(tt$p))
}))
write.csv(tests, file.path(paths$tables, "functional_form_tests.csv"), row.names = FALSE)
print(tests)

hr <- rbind(uacr_row(fit_spline, "Spline age, BMI and eGFR (primary)"),
            uacr_row(fit_linear, "Linear age, BMI and eGFR"),
            uacr_row(fit_cycle,  "Spline age, BMI and eGFR; categorical survey cycle"))
write.csv(hr, file.path(paths$tables, "functional_form_hr.csv"), row.names = FALSE)
print(hr, digits = 3)
