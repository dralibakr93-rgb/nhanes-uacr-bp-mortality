# Design-based all-cause mortality incidence rates by UACR category. Output: incidence_by_uacr.csv

source("code/00_setup.R")
cohort <- read_cohort()
incidence_design <- update(make_design(cohort), events_1000 = 1000 * death_allcause)
incidence_rows <- lapply(levels(cohort$uacr_cat), function(level) {
  subset_design <- subset(incidence_design, uacr_cat == level)
  ratio <- svyratio(~events_1000, ~ftime_years, subset_design)
  limits <- confint(ratio)
  rows <- cohort$uacr_cat == level
  data.frame(
    uacr_category = level,
    N = sum(rows),
    deaths = sum(cohort$death_allcause[rows]),
    person_years_unweighted = sum(cohort$ftime_years[rows]),
    incidence_rate_per_1000_py = as.numeric(coef(ratio)),
    rate_lower = limits[1],
    rate_upper = limits[2],
    stringsAsFactors = FALSE
  )
})
write.csv(do.call(rbind, incidence_rows),
          file.path(paths$tables, "incidence_by_uacr.csv"), row.names = FALSE)
