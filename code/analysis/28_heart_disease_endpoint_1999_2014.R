# Heart disease or cerebrovascular death (NCHS recodes 001 or 005), 1999-2014 only, because the
# 2015-2018 public-use files report recode 005 within "all other causes". Output: heart_disease_endpoint_1999_2014.csv

source("code/00_setup.R")

cohort <- read_cohort()

full_design <- make_design(cohort)
# Both endpoints restricted to 1999-2014 so that they cover the same cycles.
mortality <- readRDS(file.path(paths$data, "mortality.rds"))
mortality_index <- match(cohort$SEQN, mortality$SEQN)
cohort$death_hd_stroke <- as.integer(
  cohort$death_allcause == 1 &
    mortality$UCOD_LEADING[mortality_index] %in% c("001", "005")
)
endpoint_cohort <- droplevels(cohort[cohort$cycle <= 8, ])
endpoint_rows <- lapply(
  list(
    "Heart disease only (UCOD 001)" = "death_hd",
    "Heart disease or cerebrovascular disease (UCOD 001 or 005)" = "death_hd_stroke"
  ),
  function(outcome) {
    fit <- quietly(svycoxph(
      model_formula("M3", outcome = outcome),
      design = make_design(endpoint_cohort), model = TRUE
    ))
    estimates <- extract_uacr(fit)
    data.frame(
      events = sum(model.response(model.frame(fit))[, "status"]),
      lowgrade_HR = estimates$HR[1],
      lowgrade_lower = estimates$lower[1],
      lowgrade_upper = estimates$upper[1],
      albuminuria_HR = estimates$HR[2],
      albuminuria_lower = estimates$lower[2],
      albuminuria_upper = estimates$upper[2]
    )
  }
)
endpoint_results <- do.call(rbind, endpoint_rows)
endpoint_results$endpoint <- names(endpoint_rows)
endpoint_results$cycles <- "NHANES 1999-2014"
endpoint_results <- endpoint_results[, c("endpoint", setdiff(names(endpoint_results), "endpoint"))]
write.csv(endpoint_results,
          file.path(paths$tables, "heart_disease_endpoint_1999_2014.csv"), row.names = FALSE)
