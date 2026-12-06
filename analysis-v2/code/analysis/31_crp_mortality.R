# Mortality models before and after adding log(CRP), within each CRP assay block. Output: crp_adjusted_mortality.csv

source("code/00_setup.R")

cohort <- read_cohort()
cohort$crp_mg_l <- cohort$crp_mgL
cohort$log_crp <- log(cohort$crp_mg_l)

full_design <- make_design(cohort)
crp_mortality_rows <- list()
for (assay in c("standard CRP", "hs-CRP")) {
  assay_rows <- cohort$crp_assay == assay & !is.na(cohort$log_crp)
  assay_design <- full_design[which(assay_rows), ]
  formulas <- list(
    "Model 3" = model_formula("M3"),
    "Model 3 + log CRP" = update(model_formula("M3"), . ~ . + log_crp)
  )
  crp_mortality_rows[[assay]] <- do.call(rbind, lapply(names(formulas), function(label) {
    fit <- quietly(svycoxph(formulas[[label]], design = assay_design, model = TRUE))
    estimates <- extract_uacr(fit)
    data.frame(
      assay = assay,
      model = label,
      N = fit$n,
      deaths = sum(model.response(model.frame(fit))[, "status"]),
      lowgrade_HR = estimates$HR[1],
      lowgrade_lower = estimates$lower[1],
      lowgrade_upper = estimates$upper[1],
      albuminuria_HR = estimates$HR[2],
      albuminuria_lower = estimates$lower[2],
      albuminuria_upper = estimates$upper[2],
      stringsAsFactors = FALSE
    )
  }))
}
write.csv(do.call(rbind, crp_mortality_rows),
          file.path(paths$tables, "crp_adjusted_mortality.csv"), row.names = FALSE)
