# Read the raw NHANES .xpt files and the 2019 Linked Mortality Files into R.
# Outputs (data/analytic): raw_domains.rds, mortality.rds, crp.rds

source("code/00_setup.R")
library(haven)

read_xpt_file <- function(stem) {
  path <- file.path(paths$raw_nhanes, paste0(stem, ".xpt"))
  if (!file.exists(path)) stop("Missing raw file: ", path, " (run code/01_download_nhanes.R)")
  d <- haven::read_xpt(path)
  d <- as.data.frame(haven::zap_label(haven::zap_labels(haven::zap_formats(d))))
  d$source_file <- paste0(stem, ".xpt")
  d
}
## Cycles differ in which questions were asked, so columns are unioned.
raw_domains <- lapply(nhanes_files, function(stems) as.data.frame(bind_rows(lapply(stems, read_xpt_file))))
saveRDS(raw_domains, file.path(paths$data, "raw_domains.rds"))
for (nm in names(raw_domains)) cat(sprintf("  %-18s %7d rows\n", nm, nrow(raw_domains[[nm]])))

## Linked Mortality Files: fixed-width layout from the NCHS public-use documentation.
mort_files <- sort(list.files(paths$raw_mortality, pattern = "MORT_2019_PUBLIC\\.dat$", full.names = TRUE))
stopifnot(length(mort_files) == 10)
read_mort <- function(f) {
  x <- utils::read.fwf(f, widths = c(14, 1, 1, 3, 1, 1, 1, 4, 8, 8, 3, 3),
                       col.names = c("SEQN", "ELIGSTAT", "MORTSTAT", "UCOD_LEADING", "DIABETES",
                                     "HYPERTEN", "DODQTR", "DODYEAR", "WGT_NEW", "SA_WGT_NEW",
                                     "PERMTH_INT", "PERMTH_EXM"),
                       colClasses = "character", na.strings = c("", "."))
  x <- as.data.frame(lapply(x, trimws))
  x[x == "" | x == "."] <- NA
  num <- setdiff(names(x), "UCOD_LEADING")
  x[num] <- lapply(x[num], as.numeric)
  x$source_file <- basename(f)
  x
}
mortality <- bind_rows(lapply(mort_files, read_mort))
saveRDS(mortality, file.path(paths$data, "mortality.rds"))
cat("Mortality records:", nrow(mortality), "\n")

## C-reactive protein. Standard CRP (1999-2010; LBXCRP, mg/dL) and high-sensitivity CRP
## (2015-2018; LBXHSCRP, mg/L) use different assays and are kept as separate blocks.
std <- bind_rows(raw_domains$crp_legacy[, c("SEQN", "LBXCRP")], raw_domains$crp[, c("SEQN", "LBXCRP")])
std <- std[!is.na(std$LBXCRP), ]
hs  <- raw_domains$hscrp[!is.na(raw_domains$hscrp$LBXHSCRP), c("SEQN", "LBXHSCRP")]
crp <- rbind(data.frame(SEQN = std$SEQN, crp_mgL = std$LBXCRP * 10, crp_assay = "standard CRP"),
             data.frame(SEQN = hs$SEQN, crp_mgL = hs$LBXHSCRP, crp_assay = "hs-CRP"))
crp <- crp[!duplicated(crp$SEQN), ]
saveRDS(crp, file.path(paths$data, "crp.rds"))
print(table(crp$crp_assay))
