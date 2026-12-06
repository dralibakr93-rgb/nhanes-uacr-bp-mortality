# Shared setup: packages, paths, raw-file list, survey design, covariate sets and helpers.
# Sourced by every script. Run all scripts from the repository root.

required_packages <- c("survey", "survival", "mice", "mitools", "MASS", "Hmisc",
                       "dplyr", "haven", "ggplot2", "ragg", "scales", "cowplot")
missing_packages <- setdiff(required_packages, rownames(installed.packages()))
if (length(missing_packages)) stop("Missing R packages: ", paste(missing_packages, collapse = ", "))

suppressPackageStartupMessages({
  library(survey)
  library(survival)
  library(dplyr)
})
options(survey.lonely.psu = "adjust", stringsAsFactors = FALSE, dplyr.summarise.inform = FALSE)
set.seed(20260629)

paths <- list(
  raw_nhanes    = "data/raw/nhanes",
  raw_mortality = "data/raw/mortality",
  data          = "data/analytic",
  tables        = "results/tables",
  figures       = "results/figures"
)
invisible(lapply(paths, dir.create, recursive = TRUE, showWarnings = FALSE))

## NHANES public-use files, by domain. 1999-2000 files carry no cycle letter.
## The *_legacy domains are the 1999-2004 files that NHANES renamed from 2005 onward.
cyc <- LETTERS[2:10]
nhanes_files <- list(
  demo   = c("DEMO", paste0("DEMO_", cyc)),
  bpx    = c("BPX",  paste0("BPX_",  cyc)),
  bpq    = c("BPQ",  paste0("BPQ_",  cyc)),
  bmx    = c("BMX",  paste0("BMX_",  cyc)),
  smq    = c("SMQ",  paste0("SMQ_",  cyc)),
  diq    = c("DIQ",  paste0("DIQ_",  cyc)),
  mcq    = c("MCQ",  paste0("MCQ_",  cyc)),
  rxq    = c("RXQ_RX", paste0("RXQ_RX_", cyc)),
  alb_cr = paste0("ALB_CR_", LETTERS[4:10]),
  biopro = paste0("BIOPRO_", LETTERS[4:10]),
  ghb    = paste0("GHB_",    LETTERS[4:10]),
  hdl    = paste0("HDL_",    LETTERS[4:10]),
  tchol  = paste0("TCHOL_",  LETTERS[4:10]),
  trigly = paste0("TRIGLY_", LETTERS[4:10]),
  glu    = paste0("GLU_",    LETTERS[4:10]),
  crp    = paste0("CRP_",    LETTERS[4:6]),
  hscrp  = paste0("HSCRP_",  LETTERS[9:10]),
  urine_alb_legacy = c("LAB16",   "L16_B",   "L16_C"),
  scr_legacy       = c("LAB18",   "L40_B",   "L40_C"),
  hba1c_legacy     = c("LAB10",   "L10_B",   "L10_C"),
  glu_legacy       = c("LAB10AM", "L10AM_B", "L10AM_C"),
  lipid_legacy_tc  = c("LAB13",   "L13_B",   "L13_C"),
  lipid_legacy_tg  = c("LAB13AM", "L13AM_B", "L13AM_C"),
  crp_legacy       = c("LAB11",   "L11_B",   "L11_C")
)

## Survey design and data preparation
prepare_cohort <- function(data) {
  data$uacr_cat <- droplevels(data$uacr_cat)
  data$bp_stage <- droplevels(data$bp_stage)
  data$smoking  <- droplevels(data$smoking)
  data$race_eth <- droplevels(data$race_eth)
  data$educ     <- factor(data$educ)
  data
}
quietly <- function(expr) {
  value <- NULL
  suppressMessages(capture.output(value <- eval.parent(substitute(expr))))
  value
}
make_design <- function(data, weight = "wt_pooled") {
  quietly(svydesign(ids = ~psu, strata = ~strata, weights = as.formula(paste0("~", weight)),
                    nest = TRUE, data = data))
}
read_cohort <- function() prepare_cohort(readRDS(file.path(paths$data, "cohort.rds")))

## Covariate sets
## Age, body-mass index and eGFR enter as restricted cubic splines with 4 knots at the
## 5th, 35th, 65th and 95th percentiles of the analytic cohort. Each spline is the variable
## itself plus two non-linear basis columns (<var>_nl1, <var>_nl2) created in 03_derive_cohort.R.
spline_vars <- c("age", "bmi", "egfr")
nl <- function(v) paste0(v, "_nl", 1:2)
model_terms <- list(
  M1 = character(),
  M2 = c("age", nl("age"), "sex_female", "race_eth", "cycle"),
  M3 = c("age", nl("age"), "sex_female", "race_eth", "cycle", "bmi", nl("bmi"),
         "smoking", "dm_main", "bp_stage", "egfr", nl("egfr"))
)
model_terms$M3_dyslipidemia <- c(model_terms$M3, "dyslipidemia_main")
model_terms$M3_socioeconomic <- c(model_terms$M3, "pir", "educ")
## Linear age, BMI and eGFR (sensitivity analysis).
model_terms$M3_linear <- c("age", "sex_female", "race_eth", "cycle", "bmi", "smoking",
                           "dm_main", "bp_stage", "egfr")

## Remove a variable and, for spline variables, its non-linear columns.
drop_terms <- function(terms, vars) {
  drop <- unlist(lapply(vars, function(v) if (v %in% spline_vars) c(v, nl(v)) else v))
  setdiff(terms, drop)
}
## Variables (not basis columns) needed for complete-case selection.
base_vars <- function(terms) unique(sub("_nl[12]$", "", terms))

model_formula <- function(model, outcome = "death_allcause", exposure = "uacr_cat",
                          time = "ftime_years", terms = model_terms[[model]]) {
  rhs <- c(exposure, terms)
  as.formula(sprintf("Surv(%s, %s) ~ %s", time, outcome, paste(rhs, collapse = " + ")))
}

## Restricted cubic spline basis (Harrell) with fixed knots; NA stays NA.
rcs_basis <- function(x, knots) {
  out <- matrix(NA_real_, nrow = length(x), ncol = length(knots) - 2)
  ok <- !is.na(x)
  out[ok, ] <- Hmisc::rcspline.eval(x[ok], knots = knots, inclx = FALSE)
  out
}

## Output helpers
fmt_ci <- function(hr, lo, hi) sprintf("%.2f (%.2f-%.2f)", hr, lo, hi)
fmt_p  <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))

extract_uacr <- function(fit, pattern = "^uacr_cat") {
  s <- quietly(summary(fit))
  rows <- grep(pattern, rownames(s$conf.int))
  data.frame(level = c("Low-grade", "Albuminuria")[seq_along(rows)],
             HR = s$conf.int[rows, 1], lower = s$conf.int[rows, 3], upper = s$conf.int[rows, 4],
             p = s$coefficients[rows, ncol(s$coefficients)], stringsAsFactors = FALSE)
}
n_events <- function(fit) sum(model.response(model.frame(fit))[, "status"])

## One-row summary of a fitted model: N, events, and both UACR hazard ratios.
uacr_row <- function(fit, label) {
  e <- extract_uacr(fit)
  data.frame(analysis = label, N = fit$n, events = n_events(fit),
             lowgrade_HR = e$HR[1], lowgrade_lower = e$lower[1], lowgrade_upper = e$upper[1],
             lowgrade_p = e$p[1],
             albuminuria_HR = e$HR[2], albuminuria_lower = e$lower[2],
             albuminuria_upper = e$upper[2], albuminuria_p = e$p[2], stringsAsFactors = FALSE)
}
