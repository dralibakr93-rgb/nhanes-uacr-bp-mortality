# Heart-disease mortality (cause-specific Cox), Models 1-3, and Model 3 with income and education
# in participants with complete data. Outputs: models_heart_disease.csv, heart_disease_socioeconomic.csv

source("code/00_setup.R")

cohort <- read_cohort()

fit_uacr_design <- function(fit_design, formula, label) {
  fit <- svycoxph(formula, design = fit_design, model = TRUE)
  estimates <- extract_uacr(fit)
  model_frame <- model.frame(fit)
  event_count <- sum(model.response(model_frame)[, "status"])
  data.frame(
    analysis = label,
    N = fit$n,
    events = event_count,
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

full_design <- make_design(cohort)
heart_rows <- lapply(c("M1", "M2", "M3"), function(model) {
  result <- fit_uacr_design(
    full_design, model_formula(model, outcome = "death_hd"),
    paste("Model", substring(model, 2))
  )
  result$model <- model
  result
})
heart_results <- do.call(rbind, heart_rows)
write.csv(heart_results,
          file.path(paths$tables, "models_heart_disease.csv"),
          row.names = FALSE)

ses_vars <- base_vars(model_terms$M3_socioeconomic)
ses_design <- subset(full_design, complete.cases(cohort[, ses_vars]))
ses_rows <- rbind(
  fit_uacr_design(ses_design, model_formula("M3", outcome = "death_hd"),
                  "Model 3, participants with complete income and education data"),
  fit_uacr_design(ses_design, model_formula("M3_socioeconomic", outcome = "death_hd"),
                  "Model 3 + income-to-poverty ratio and education, same participants")
)
write.csv(ses_rows, file.path(paths$tables, "heart_disease_socioeconomic.csv"), row.names = FALSE)
