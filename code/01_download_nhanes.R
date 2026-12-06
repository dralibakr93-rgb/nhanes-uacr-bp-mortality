# Download the NHANES 1999-2018 public-use files used in the analysis from the CDC website.
# Files already present in data/raw are skipped. Run from the repository root.
#   NHANES .xpt files            -> data/raw/nhanes/
#   2019 Linked Mortality Files  -> data/raw/mortality/

source("code/00_setup.R")

cycle_folder <- c("1999", "2001", "2003", "2005", "2007", "2009", "2011", "2013", "2015", "2017")
names(cycle_folder) <- c("", "B", "C", "D", "E", "F", "G", "H", "I", "J")
suffix_of <- function(stem) {
  last <- sub(".*_", "", stem)
  if (grepl("_", stem) && nchar(last) == 1L && last %in% names(cycle_folder)) last else ""
}

options(timeout = 600)
stems <- unlist(nhanes_files, use.names = FALSE)
for (stem in stems) {
  dest <- file.path(paths$raw_nhanes, paste0(stem, ".xpt"))
  if (file.exists(dest)) next
  url <- sprintf("https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/%s/DataFiles/%s.xpt",
                 unname(cycle_folder[match(suffix_of(stem), names(cycle_folder))]), stem)
  cat("Downloading", url, "\n")
  download.file(url, dest, mode = "wb", quiet = TRUE)
}

mort_years <- c("1999_2000", "2001_2002", "2003_2004", "2005_2006", "2007_2008",
                "2009_2010", "2011_2012", "2013_2014", "2015_2016", "2017_2018")
for (y in mort_years) {
  f <- sprintf("NHANES_%s_MORT_2019_PUBLIC.dat", y)
  dest <- file.path(paths$raw_mortality, f)
  if (file.exists(dest)) next
  url <- paste0("https://ftp.cdc.gov/pub/Health_Statistics/NCHS/datalinkage/linked_mortality/", f)
  cat("Downloading", url, "\n")
  download.file(url, dest, mode = "wb", quiet = TRUE)
}
cat("Raw files present:", length(list.files(paths$raw_nhanes)), "NHANES,",
    length(list.files(paths$raw_mortality)), "mortality\n")
