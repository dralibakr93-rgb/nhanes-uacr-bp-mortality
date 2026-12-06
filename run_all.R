# Run the complete analysis from the raw NHANES files to every table and figure.
# Usage, from the repository root:  Rscript run_all.R
# Stages: download raw files (skipped when present) -> read -> derive cohort -> export CSV -> analyses -> figures.

invisible(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"))   # figure labels use UTF-8 symbols
run <- function(path) {
  cat("\n>>", path, "\n")
  started <- Sys.time()
  sys.source(path, envir = new.env(parent = globalenv()))
  cat(sprintf("   done in %.0f s\n", as.numeric(difftime(Sys.time(), started, units = "secs"))))
}

run("code/01_download_nhanes.R")
run("code/02_read_nhanes.R")
run("code/03_derive_cohort.R")
run("code/04_export_analytic_dataset.R")
for (f in sort(list.files("code/analysis", pattern = "[.]R$", full.names = TRUE))) run(f)
for (f in sort(list.files("code/figures", pattern = "[.]R$", full.names = TRUE))) run(f)

writeLines(capture.output(sessionInfo()), "environment/sessionInfo.txt")
cat("\nAll stages complete.\n")
