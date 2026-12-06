# Scaled Schoenfeld-residual proportional-hazards tests (unweighted Model 3). Output: ph_diagnostics.csv

source("code/00_setup.R")
cohort <- read_cohort()
m3_required <- unique(c(
  "ftime_years", "death_allcause", "uacr_cat", model_terms$M3,
  "wt_pooled", "strata", "psu"
))
m3_cc <- cohort[complete.cases(cohort[, m3_required]), ]
ph_fit <- coxph(model_formula("M3"), data = m3_cc, x = TRUE)
ph_test <- cox.zph(ph_fit, terms = TRUE, global = TRUE)
ph_table <- data.frame(
  term = rownames(ph_test$table),
  chisq = ph_test$table[, "chisq"],
  df = ph_test$table[, "df"],
  p = ph_test$table[, "p"],
  method = "Unweighted Schoenfeld-residual test"
)
write.csv(ph_table, file.path(paths$tables, "ph_diagnostics.csv"),
          row.names = FALSE)
