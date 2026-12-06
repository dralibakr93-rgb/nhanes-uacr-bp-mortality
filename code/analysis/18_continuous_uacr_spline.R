# Continuous UACR (log2 scale), Model 3, for all-cause and heart-disease mortality:
#  - hazard ratio per doubling of UACR;
#  - restricted cubic spline of log2(UACR) with 4 knots (5th, 35th, 65th, 95th percentiles),
#    10 mg/g as reference, with design-based tests of overall association and non-linearity.
# Outputs: continuous_uacr_spline.csv, uacr_spline_curve.csv (plotting grid for the figures)

source("code/00_setup.R")
cohort <- read_cohort()
knots <- as.numeric(quantile(cohort$uacr_log2, c(0.05, 0.35, 0.65, 0.95), na.rm = TRUE))
uacr_basis <- function(log2_uacr) {
  b <- Hmisc::rcspline.eval(log2_uacr, knots = knots, inclx = TRUE)
  colnames(b) <- c("rcs_linear", "rcs_nonlinear1", "rcs_nonlinear2"); b
}
spline_data <- cbind(cohort, uacr_basis(cohort$uacr_log2))
design <- make_design(spline_data)
grid_mg_g <- exp(seq(log(quantile(cohort$uacr, 0.01)), log(quantile(cohort$uacr, 0.99)), length.out = 400))

fit_outcome <- function(outcome) {
  linear_fit <- svycoxph(update(model_formula("M3", outcome = outcome), . ~ uacr_log2 + . - uacr_cat),
                         design = design)
  per_doubling <- quietly(summary(linear_fit))$conf.int["uacr_log2", c(1, 3, 4)]
  spline_fit <- svycoxph(as.formula(paste0(
    "Surv(ftime_years, ", outcome, ") ~ rcs_linear + rcs_nonlinear1 + rcs_nonlinear2 + ",
    paste(model_terms$M3, collapse = " + "))), design = design)
  sp <- c("rcs_linear", "rcs_nonlinear1", "rcs_nonlinear2")
  beta <- coef(spline_fit)[sp]; V <- vcov(spline_fit)[sp, sp]
  contrast <- function(mg_g) {
    D <- sweep(uacr_basis(log2(mg_g)), 2, uacr_basis(log2(10)))
    lp <- drop(D %*% beta); se <- sqrt(pmax(0, rowSums((D %*% V) * D)))
    data.frame(uacr_mg_g = mg_g, HR = exp(lp), lower = exp(lp - qnorm(0.975) * se),
               upper = exp(lp + qnorm(0.975) * se))
  }
  at <- contrast(c(15, 30, 100))
  summary_row <- data.frame(
    outcome = outcome, N = spline_fit$n, events = n_events(spline_fit),
    HR_per_doubling = per_doubling[1], lower = per_doubling[2], upper = per_doubling[3],
    p_overall_spline = regTermTest(spline_fit, ~rcs_linear + rcs_nonlinear1 + rcs_nonlinear2)$p,
    p_nonlinearity = regTermTest(spline_fit, ~rcs_nonlinear1 + rcs_nonlinear2)$p,
    HR_15 = at$HR[1], lower_15 = at$lower[1], upper_15 = at$upper[1],
    HR_30 = at$HR[2], lower_30 = at$lower[2], upper_30 = at$upper[2],
    HR_100 = at$HR[3], lower_100 = at$lower[3], upper_100 = at$upper[3],
    knot_1_mg_g = 2^knots[1], knot_2_mg_g = 2^knots[2], knot_3_mg_g = 2^knots[3], knot_4_mg_g = 2^knots[4])
  list(summary = summary_row, curve = cbind(outcome = outcome, contrast(grid_mg_g)))
}
res <- lapply(c("death_allcause", "death_hd"), fit_outcome)
summary_tab <- do.call(rbind, lapply(res, `[[`, "summary"))
write.csv(summary_tab, file.path(paths$tables, "continuous_uacr_spline.csv"), row.names = FALSE)
write.csv(do.call(rbind, lapply(res, `[[`, "curve")), file.path(paths$tables, "uacr_spline_curve.csv"),
          row.names = FALSE)
print(summary_tab, digits = 3)
