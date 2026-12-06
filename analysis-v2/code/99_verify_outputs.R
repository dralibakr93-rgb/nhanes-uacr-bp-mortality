# Independent check of the headline results.
# Recomputes the cohort size, deaths and the Model 1-3 all-cause hazard ratios directly from
# data/analytic/cohort.rds and compares them with results/tables/models_allcause.csv and
# results/tables/cohort_flow.csv. Prints one PASS/FAIL line per check and a final summary.
# Usage, from the analysis-v2 directory:  Rscript code/99_verify_outputs.R

source("code/00_setup.R")
cohort <- read_cohort()
design <- make_design(cohort)
checks <- list()
check <- function(label, observed, expected) {
  ok <- identical(as.character(observed), as.character(expected))
  cat(sprintf("%-4s %-45s observed %-20s expected %s\n", if (ok) "PASS" else "FAIL",
              label, observed, expected))
  checks[[label]] <<- ok
}

flow <- read.csv(file.path(paths$tables, "cohort_flow.csv"), stringsAsFactors = FALSE)
check("Analytic cohort N", nrow(cohort), flow[nrow(flow), ncol(flow)])
check("All-cause deaths", sum(cohort$death_allcause), 3446)

shipped <- read.csv(file.path(paths$tables, "models_allcause.csv"), stringsAsFactors = FALSE)
for (model in c("M1", "M2", "M3")) {
  fit <- svycoxph(model_formula(model), design = design)
  e <- extract_uacr(fit)
  row <- shipped[shipped$model == model, ]
  check(paste(model, "N"), fit$n, row$N)
  check(paste(model, "low-grade HR (95% CI)"), fmt_ci(e$HR[1], e$lower[1], e$upper[1]), row$lowgrade)
  check(paste(model, "albuminuria HR (95% CI)"), fmt_ci(e$HR[2], e$lower[2], e$upper[2]), row$albuminuria)
}

passed <- sum(unlist(checks))
cat(sprintf("\n%s: %d of %d checks passed\n",
            if (passed == length(checks)) "VERIFIED" else "NOT VERIFIED", passed, length(checks)))
