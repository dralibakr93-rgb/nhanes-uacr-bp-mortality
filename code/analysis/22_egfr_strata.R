# UACR associations within eGFR strata and the UACR-by-eGFR interaction. Output: egfr_strata.csv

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
cohort$egfr_group <- cut(
  cohort$egfr, breaks = c(60, 75, 90, Inf), right = FALSE,
  labels = c("60-74", "75-89", ">=90")
)
egfr_adjustment <- drop_terms(model_terms$M3, "egfr")
egfr_formula <- as.formula(paste0(
  "Surv(ftime_years, death_allcause) ~ uacr_cat + ",
  paste(egfr_adjustment, collapse = " + ")
))
egfr_full_design <- make_design(cohort)
egfr_rows <- lapply(levels(cohort$egfr_group), function(group) {
  fit_uacr_design(
    subset(egfr_full_design, egfr_group == group), egfr_formula,
    paste("eGFR", group)
  )
})
interaction_design <- egfr_full_design
interaction_base <- as.formula(paste0(
  "Surv(ftime_years, death_allcause) ~ uacr_cat + egfr_group + ",
  paste(egfr_adjustment, collapse = " + ")
))
interaction_fit <- svycoxph(
  update(interaction_base, . ~ . + uacr_cat:egfr_group),
  design = interaction_design
)
interaction_test <- regTermTest(interaction_fit, ~uacr_cat:egfr_group)
egfr_results <- do.call(rbind, egfr_rows)
egfr_results$interaction_p <- rep(as.numeric(interaction_test$p),
                                  nrow(egfr_results))
write.csv(egfr_results, file.path(paths$tables, "egfr_strata.csv"),
          row.names = FALSE)
