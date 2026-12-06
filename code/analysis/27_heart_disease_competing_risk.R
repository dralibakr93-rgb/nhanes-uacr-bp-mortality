# Heart-disease mortality: cause-specific Cox and Fine-Gray subdistribution hazards (Model 3).
# Non-heart-disease deaths are censored in the cause-specific model and treated as competing
# events in the Fine-Gray model. survival::finegray() expands the data with inverse-probability-
# of-censoring weights (IPCW); it estimates the censoring distribution with an unweighted
# Kaplan-Meier even when observation weights are supplied. Two specifications are reported:
#   A. IPCW from the unweighted censoring distribution, multiplied by the survey weight.
#   B. IPCW from the survey-weighted censoring distribution (the survey weights are passed to
#      the censoring survfit call), so the analysis weight is IPCW x survey weight throughout.
# Both are fitted with svycoxph on the NHANES design (strata and PSUs), which also accounts for
# the repeated rows that finegray() creates for participants with a competing death.
# Output: heart_disease_competing_risk.csv

source("code/00_setup.R")
cohort <- read_cohort()
need <- unique(c("SEQN", "ftime_years", "death_allcause", "death_hd", "uacr_cat",
                 model_terms$M3, "wt_pooled", "strata", "psu"))
d <- cohort[complete.cases(cohort[, need]), need]
d$event_type <- factor(ifelse(d$death_hd == 1, 1, ifelse(d$death_allcause == 1, 2, 0)),
                       levels = 0:2, labels = c("Censored", "Heart disease", "Other death"))

cause_fit <- svycoxph(model_formula("M3", outcome = "death_hd"), design = make_design(d))

## finegray() with the survey weights used for the censoring distribution
finegray_survey <- survival::finegray
src <- deparse(finegray_survey)
target <- grep("Gsurv <- survfit\\(", src)
stopifnot(length(target) == 1)
src[target + 1] <- sub("~ istrat, se.fit = FALSE\\)",
                       "~ istrat, weights = user.weights, se.fit = FALSE)", src[target + 1])
stopifnot(grepl("weights = user.weights", src[target + 1]))
finegray_survey <- eval(parse(text = paste(src, collapse = "\n")))
environment(finegray_survey) <- asNamespace("survival")

fg_vars <- setdiff(names(d), c("death_allcause", "death_hd"))
fg_A <- finegray(Surv(ftime_years, event_type) ~ ., data = d[, fg_vars], etype = "Heart disease")
fg_A$analysis_weight <- fg_A$fgwt * fg_A$wt_pooled
fg_B <- finegray_survey(Surv(ftime_years, event_type) ~ ., data = d[, fg_vars],
                        weights = wt_pooled, etype = "Heart disease")
fg_B$analysis_weight <- fg_B$fgwt
fg_formula <- as.formula(paste("Surv(fgstart, fgstop, fgstatus) ~",
                               paste(c("uacr_cat", model_terms$M3), collapse = " + ")))
fit_fg <- function(fg_data) {
  svycoxph(fg_formula, design = svydesign(ids = ~psu, strata = ~strata, weights = ~analysis_weight,
                                          nest = TRUE, data = fg_data))
}
fg_row <- function(fit, label) {
  e <- extract_uacr(fit)
  data.frame(analysis = label, N = nrow(d), events = sum(d$death_hd),
             lowgrade_HR = e$HR[1], lowgrade_lower = e$lower[1], lowgrade_upper = e$upper[1],
             lowgrade_p = e$p[1], albuminuria_HR = e$HR[2], albuminuria_lower = e$lower[2],
             albuminuria_upper = e$upper[2], albuminuria_p = e$p[2])
}
results <- rbind(
  uacr_row(cause_fit, "Cause-specific Cox, survey-weighted"),
  fg_row(fit_fg(fg_A), "Fine-Gray, IPCW from unweighted censoring distribution x survey weight"),
  fg_row(fit_fg(fg_B), "Fine-Gray, IPCW from survey-weighted censoring distribution x survey weight")
)
results$other_deaths <- sum(d$event_type == "Other death")
write.csv(results, file.path(paths$tables, "heart_disease_competing_risk.csv"), row.names = FALSE)
print(results, digits = 3)
