# All-cause mortality, Models 1-3 (complete case). Output: models_allcause.csv

source("code/00_setup.R")
cohort <- read_cohort()
design <- make_design(cohort)

complete_case_rows <- list()
fits_complete_case <- list()

for (model in c("M1", "M2", "M3")) {
  fit <- svycoxph(model_formula(model), design = design)
  fits_complete_case[[model]] <- fit
  estimates <- extract_uacr(fit)
  model_frame <- model.frame(fit)
  events <- sum(model.response(model_frame)[, "status"])
  complete_case_rows[[model]] <- data.frame(
    analysis = "Complete-case",
    model = model,
    N = fit$n,
    events = events,
    lowgrade = fmt_ci(estimates$HR[1], estimates$lower[1], estimates$upper[1]),
    lowgrade_p = fmt_p(estimates$p[1]),
    albuminuria = fmt_ci(estimates$HR[2], estimates$lower[2], estimates$upper[2]),
    albuminuria_p = fmt_p(estimates$p[2]),
    stringsAsFactors = FALSE
  )
}
complete_case_results <- do.call(rbind, complete_case_rows)
write.csv(complete_case_results,
          file.path(paths$tables, "models_allcause.csv"),
          row.names = FALSE)
