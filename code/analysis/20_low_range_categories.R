# Expanded low-range UACR categories (<5, 5-9, 10-29, >=30 mg/g) and trend. Output: low_range_uacr_categories.csv

source("code/00_setup.R")

cohort <- read_cohort()

full_design <- make_design(cohort)
cohort$uacr_four <- cut(
  cohort$uacr, breaks = c(-Inf, 5, 10, 30, Inf), right = FALSE,
  labels = c("<5 mg/g", "5-9 mg/g", "10-29 mg/g", ">=30 mg/g")
)
low_range_formula <- as.formula(paste0(
  "Surv(ftime_years, death_allcause) ~ uacr_four + ",
  paste(model_terms$M3, collapse = " + ")
))
low_range_design <- make_design(cohort)
low_range_fit <- quietly(svycoxph(low_range_formula, design = low_range_design, model = TRUE))
low_range_summary <- quietly(summary(low_range_fit))
low_range_indices <- grep("^uacr_four", rownames(low_range_summary$conf.int))
low_range_rows <- list(data.frame(
  uacr_category = "<5 mg/g", N = sum(cohort$uacr_four == "<5 mg/g"),
  deaths = sum(cohort$death_allcause[cohort$uacr_four == "<5 mg/g"]),
  HR = 1, lower = NA, upper = NA, p = NA
))
for (index in low_range_indices) {
  level <- sub("^uacr_four", "", rownames(low_range_summary$conf.int)[index])
  selected <- cohort$uacr_four == level
  low_range_rows[[length(low_range_rows) + 1]] <- data.frame(
    uacr_category = level,
    N = sum(selected),
    deaths = sum(cohort$death_allcause[selected]),
    HR = low_range_summary$conf.int[index, 1],
    lower = low_range_summary$conf.int[index, 3],
    upper = low_range_summary$conf.int[index, 4],
    p = low_range_summary$coefficients[index, ncol(low_range_summary$coefficients)]
  )
}
cohort$uacr_four_score <- as.numeric(cohort$uacr_four) - 1
trend_design <- quietly(update(
  low_range_design, uacr_four_score = as.numeric(uacr_four) - 1
))
trend_fit <- quietly(svycoxph(
  update(model_formula("M3"), . ~ uacr_four_score + . - uacr_cat),
  design = trend_design
))
trend_summary <- quietly(summary(trend_fit))
trend_p <- trend_summary$coefficients[
  "uacr_four_score", ncol(trend_summary$coefficients)
]
low_range_results <- do.call(rbind, low_range_rows)
low_range_results$p_trend <- trend_p
write.csv(low_range_results,
          file.path(paths$tables, "low_range_uacr_categories.csv"), row.names = FALSE)
