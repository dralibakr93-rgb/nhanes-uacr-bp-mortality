# Derive the analytic cohort (NHANES 1999-2018, age >=30, eGFR >=60, no self-reported CVD).
# Outputs: data/analytic/cohort.rds, results/tables/cohort_flow.csv, results/tables/spline_knots.csv

source("code/00_setup.R")
source("code/helpers/ckdepi_2021.R")
rd   <- readRDS(file.path(paths$data, "raw_domains.rds"))
mort <- readRDS(file.path(paths$data, "mortality.rds"))
crp  <- readRDS(file.path(paths$data, "crp.rds"))
N <- function(x) suppressWarnings(as.numeric(x))
first_non_missing <- function(a, b) bind_rows(a, b) %>% filter(!is.na(val)) %>% distinct(SEQN, .keep_all = TRUE)

## NHANES special-missing codes (7 = refused, 9 = don't know)
na79 <- function(x) { x[x %in% c(7, 9)] <- NA; x }
bpq <- rd$bpq %>% mutate(BPQ020 = na79(BPQ020), BPQ040A = na79(BPQ040A), BPQ050A = na79(BPQ050A))
diq <- rd$diq %>% mutate(DIQ010 = na79(DIQ010), DIQ050 = na79(DIQ050), DIQ070 = na79(DIQ070))
mcq <- rd$mcq %>% mutate(across(c(MCQ160B, MCQ160C, MCQ160D, MCQ160E, MCQ160F), na79))
smq <- rd$smq %>% mutate(SMQ020 = na79(SMQ020), SMQ040 = na79(SMQ040))
demo <- rd$demo %>% mutate(DMDEDUC2 = na79(DMDEDUC2))

P <- demo %>% transmute(SEQN, age = RIDAGEYR, sex_female = (RIAGENDR == 2), race = RIDRETH1,
  educ = DMDEDUC2, pir = INDFMPIR, ridexprg = RIDEXPRG, cycle = SDDSRVYR,
  wt2 = WTMEC2YR, wt4 = WTMEC4YR, strata = SDMVSTRA, psu = SDMVPSU)

## Blood pressure: discard the first valid reading and average the rest (at least two needed)
avg_drop_first <- function(...) { v <- c(...); v <- v[!is.na(v)]; if (length(v) >= 2) mean(v[-1]) else NA_real_ }
bp <- rd$bpx %>% rowwise() %>% mutate(
  sbp = avg_drop_first(BPXSY1, BPXSY2, BPXSY3, BPXSY4),
  dbp = avg_drop_first(BPXDI1, BPXDI2, BPXDI3, BPXDI4)) %>% ungroup() %>% select(SEQN, sbp, dbp)

## Prescription-medication flags (generic names in the NHANES prescription file)
ANTIHTN <- paste0("LISINOPRIL|ENALAPRIL|RAMIPRIL|BENAZEPRIL|CAPTOPRIL|QUINAPRIL|FOSINOPRIL|LOSARTAN|",
  "VALSARTAN|IRBESARTAN|OLMESARTAN|TELMISARTAN|CANDESARTAN|AZILSARTAN|AMLODIPINE|NIFEDIPINE|",
  "DILTIAZEM|VERAPAMIL|FELODIPINE|NICARDIPINE|METOPROLOL|ATENOLOL|CARVEDILOL|BISOPROLOL|PROPRANOLOL|",
  "LABETALOL|NEBIVOLOL|HYDROCHLOROTHIAZIDE|CHLORTHALIDONE|FUROSEMIDE|BUMETANIDE|SPIRONOLACTONE|",
  "INDAPAMIDE|TORSEMIDE|TRIAMTERENE|AMILORIDE|METOLAZONE|EPLERENONE|DOXAZOSIN|TERAZOSIN|PRAZOSIN|",
  "CLONIDINE|METHYLDOPA|HYDRALAZINE|MINOXIDIL|ALISKIREN")
UACRDRUG <- paste0("LISINOPRIL|ENALAPRIL|RAMIPRIL|BENAZEPRIL|CAPTOPRIL|QUINAPRIL|FOSINOPRIL|LOSARTAN|",
  "VALSARTAN|IRBESARTAN|OLMESARTAN|TELMISARTAN|CANDESARTAN|AZILSARTAN|ALISKIREN|SPIRONOLACTONE|",
  "EPLERENONE|FINERENONE|CANAGLIFLOZIN|DAPAGLIFLOZIN|EMPAGLIFLOZIN|ERTUGLIFLOZIN")
LIPIDRX <- paste0("ATORVASTATIN|SIMVASTATIN|ROSUVASTATIN|PRAVASTATIN|LOVASTATIN|FLUVASTATIN|",
  "PITAVASTATIN|EZETIMIBE|GEMFIBROZIL|FENOFIBRATE|FENOFIBRIC|CHOLESTYRAMINE|COLESEVELAM|COLESTIPOL|",
  "NIACIN|ALIROCUMAB|EVOLOCUMAB|BEMPEDOIC|INCLISIRAN")
APLT <- "ASPIRIN|ACETYLSALICYLIC|CLOPIDOGREL|TICAGRELOR|PRASUGREL|DIPYRIDAMOLE|TICLOPIDINE"
rxq <- rd$rxq; rxq$dn <- toupper(as.character(rxq$RXDDRUG))
RX <- rxq %>% group_by(SEQN) %>% summarise(
  rx_bp = as.integer(any(grepl(ANTIHTN, dn), na.rm = TRUE)),
  rx_uacr = as.integer(any(grepl(UACRDRUG, dn), na.rm = TRUE)),
  on_lipid_lowering = as.integer(any(grepl(LIPIDRX, dn), na.rm = TRUE)),
  on_antiplatelet_rx = as.integer(any(grepl(APLT, dn), na.rm = TRUE)))

## Antihypertensive treatment: questionnaire or prescription record
BPM <- bpq %>% transmute(SEQN, on_med_bpq = case_when(
  BPQ050A == 1 ~ 1L, BPQ050A == 2 ~ 0L, BPQ040A == 2 ~ 0L, BPQ020 == 2 ~ 0L, TRUE ~ NA_integer_))
P <- P %>% left_join(bp, by = "SEQN") %>% left_join(BPM, by = "SEQN") %>% left_join(RX, by = "SEQN") %>%
  mutate(across(c(rx_bp, rx_uacr, on_lipid_lowering, on_antiplatelet_rx), ~ coalesce(., 0L)),
         on_bp_treat = case_when(on_med_bpq == 1 | rx_bp == 1 ~ 1L, on_med_bpq == 0 & rx_bp == 0 ~ 0L,
                                 TRUE ~ NA_integer_),
         on_bp_treat_bpq = on_med_bpq)

## Six BP-treatment categories (2017 ACC/AHA thresholds); systolic and diastolic BP required
six <- c("Non-elevated BP", "Elevated BP", "Stage 1 hypertension", "Stage 2 hypertension",
         "Treated - Controlled", "Treated - Uncontrolled")
stage6 <- function(sbp, dbp, on) {
  s <- rep(NA_character_, length(sbp)); ok <- !is.na(sbp) & !is.na(dbp) & !is.na(on)
  tr <- ok & on == 1L; un <- ok & on == 0L
  s[tr & sbp < 130 & dbp < 80] <- "Treated - Controlled"
  s[tr & !(sbp < 130 & dbp < 80)] <- "Treated - Uncontrolled"
  s[un & sbp < 120 & dbp < 80] <- "Non-elevated BP"
  s[un & sbp >= 120 & sbp <= 129 & dbp < 80] <- "Elevated BP"
  s[un & !(sbp < 120 & dbp < 80) & !(sbp >= 120 & sbp <= 129 & dbp < 80) &
      ((sbp >= 130 & sbp <= 139) | (dbp >= 80 & dbp <= 89))] <- "Stage 1 hypertension"
  s[un & (sbp >= 140 | dbp >= 90)] <- "Stage 2 hypertension"
  factor(s, levels = six)
}
P$bp_stage     <- stage6(P$sbp, P$dbp, P$on_bp_treat)
P$bp_stage_bpq <- stage6(P$sbp, P$dbp, P$on_bp_treat_bpq)

## Laboratory measures (modern files plus the 1999-2004 legacy files)
scr <- first_non_missing(rd$biopro %>% transmute(SEQN, val = N(LBXSCR)),
                         rd$scr_legacy %>% transmute(SEQN, val = coalesce(N(LBXSCR), N(LBDSCR)))) %>% rename(scr = val)
alb <- first_non_missing(rd$biopro %>% transmute(SEQN, val = N(LBXSAL)),
                         rd$scr_legacy %>% transmute(SEQN, val = N(LBXSAL))) %>% rename(serum_albumin = val)
urine <- bind_rows(rd$alb_cr %>% transmute(SEQN, uma = N(URXUMA), ucr = N(URXUCR)),
                   rd$urine_alb_legacy %>% transmute(SEQN, uma = N(URXUMA), ucr = N(URXUCR))) %>%
  filter(!is.na(uma) & !is.na(ucr) & ucr > 0) %>% distinct(SEQN, .keep_all = TRUE)
hba1c <- first_non_missing(rd$ghb %>% transmute(SEQN, val = N(LBXGH)), rd$hba1c_legacy %>% transmute(SEQN, val = N(LBXGH))) %>% rename(hba1c = val)
fpg <- first_non_missing(rd$glu %>% transmute(SEQN, val = N(LBXGLU)), rd$glu_legacy %>% transmute(SEQN, val = N(LBXGLU))) %>% rename(fpg = val)
tc  <- first_non_missing(rd$tchol %>% transmute(SEQN, val = N(LBXTC)), rd$lipid_legacy_tc %>% transmute(SEQN, val = N(LBXTC))) %>% rename(tc = val)
hdl <- first_non_missing(rd$hdl %>% transmute(SEQN, val = N(LBDHDD)),
                         rd$lipid_legacy_tc %>% transmute(SEQN, val = coalesce(N(LBXHDD), N(LBDHDL)))) %>% rename(hdl = val)
tg  <- first_non_missing(rd$trigly %>% transmute(SEQN, val = N(LBXTR)), rd$lipid_legacy_tg %>% transmute(SEQN, val = N(LBXTR))) %>% rename(tg = val)
ldl <- first_non_missing(rd$trigly %>% transmute(SEQN, val = N(LBDLDL)), rd$lipid_legacy_tg %>% transmute(SEQN, val = N(LBDLDL))) %>% rename(ldl = val)
fasting_wt <- bind_rows(rd$trigly %>% transmute(SEQN, wtsaf2 = N(WTSAF2YR), wtsaf4 = NA_real_),
                        rd$lipid_legacy_tg %>% transmute(SEQN, wtsaf2 = N(WTSAF2YR), wtsaf4 = N(WTSAF4YR))) %>%
  distinct(SEQN, .keep_all = TRUE)

## Calibration (NHANES laboratory documentation):
##  Serum creatinine to the IDMS-traceable standard: 1999-2000 (LAB18; Selvin et al. 2007)
##  standard = 0.147 + 1.013 x measured; 2005-2006 (BIOPRO_D) standard = -0.016 + 0.978 x measured.
##  No correction is recommended for 2001-2004 or 2007-2018.
##  Urine creatinine measured by the Jaffe method before 2007 (1999-2006) to the enzymatic
##  method used from 2007 (ALB_CR_E analytic note), piecewise on the square-root scale (mg/dL).
adj_ucr <- function(x) ifelse(x < 75, (1.02 * sqrt(x) - 0.36)^2,
                        ifelse(x < 250, (1.05 * sqrt(x) - 0.74)^2, (1.01 * sqrt(x) - 0.10)^2))
P <- P %>% left_join(scr, by = "SEQN") %>%
  mutate(scr = case_when(cycle == 1 & !is.na(scr) ~ 0.147 + 1.013 * scr,
                         cycle == 4 & !is.na(scr) ~ -0.016 + 0.978 * scr,
                         TRUE ~ scr),
         egfr = ckdepi_2021(scr, age, sex_female)) %>%
  left_join(urine, by = "SEQN") %>%
  mutate(ucr_adj = ifelse(cycle %in% 1:4 & !is.na(ucr), adj_ucr(ucr), ucr),
         uacr = ifelse(!is.na(uma) & !is.na(ucr_adj) & ucr_adj > 0, uma / ucr_adj * 100, NA_real_)) %>%
  left_join(alb, by = "SEQN") %>% left_join(hba1c, by = "SEQN") %>% left_join(fpg, by = "SEQN") %>%
  left_join(tc, by = "SEQN") %>% left_join(hdl, by = "SEQN") %>% left_join(tg, by = "SEQN") %>%
  left_join(ldl, by = "SEQN") %>% left_join(fasting_wt, by = "SEQN") %>%
  left_join(crp, by = "SEQN")

P <- P %>% mutate(
  uacr_cat = cut(uacr, c(-Inf, 10, 30, Inf), right = FALSE,
                 labels = c("Normal UACR (<10 mg/g)", "Low-grade UACR elevation (10-29 mg/g)", "Albuminuria (>=30 mg/g)")),
  uacr_log2 = ifelse(uacr > 0, log2(uacr), NA_real_))

## Body-mass index, smoking, diabetes and dyslipidemia
P <- P %>% left_join(rd$bmx %>% transmute(SEQN, bmi = N(BMXBMI)), by = "SEQN") %>%
  left_join(smq %>% transmute(SEQN, smoking = case_when(SMQ020 == 2 ~ "Never",
    SMQ020 == 1 & SMQ040 == 3 ~ "Former", SMQ020 == 1 & SMQ040 %in% c(1, 2) ~ "Current",
    TRUE ~ NA_character_)), by = "SEQN") %>%
  left_join(diq %>% transmute(SEQN,
    dm_self = case_when(DIQ010 == 1 ~ TRUE, DIQ010 %in% c(2, 3) ~ FALSE, TRUE ~ NA),
    dm_med = case_when(DIQ050 == 1 | DIQ070 == 1 ~ TRUE, DIQ050 == 2 & DIQ070 == 2 ~ FALSE, TRUE ~ NA)),
    by = "SEQN") %>%
  mutate(smoking = factor(smoking, levels = c("Never", "Former", "Current")))
anypos <- function(...) {
  m <- cbind(...); ap <- apply(m, 1, function(r) any(r, na.rm = TRUE))
  an <- apply(m, 1, function(r) all(is.na(r))); o <- as.integer(ap); o[an] <- NA_integer_; o
}
lowhdl <- (P$sex_female & P$hdl < 50) | (!P$sex_female & P$hdl < 40)
P <- P %>% mutate(
  dm_main = anypos(hba1c >= 6.5, dm_self, dm_med),
  dm_fasting = anypos(hba1c >= 6.5, dm_self, dm_med, fpg >= 126),
  dyslipidemia_main = anypos(on_lipid_lowering == 1, tc >= 240, lowhdl),
  dyslipidemia_fasting = anypos(on_lipid_lowering == 1, tc >= 240, lowhdl, ldl >= 160, tg >= 200))

## Self-reported cardiovascular disease (CHD, angina, MI, heart failure, stroke)
P <- P %>% left_join(mcq %>% transmute(SEQN,
  prev_cvd = anypos(MCQ160B == 1, MCQ160C == 1, MCQ160D == 1, MCQ160E == 1, MCQ160F == 1)), by = "SEQN")

## Mortality through 31 December 2019. Heart-disease death = NCHS leading-cause recode 001.
M <- mort %>% transmute(SEQN, elig = ELIGSTAT, ucod_leading = UCOD_LEADING,
  ftime_years = coalesce(PERMTH_EXM, PERMTH_INT) / 12,
  death_allcause = ifelse(ELIGSTAT == 1, as.integer(MORTSTAT == 1), NA_integer_),
  death_hd = case_when(ELIGSTAT != 1 ~ NA_integer_, MORTSTAT != 1 ~ 0L, UCOD_LEADING == "001" ~ 1L, TRUE ~ 0L))
P <- P %>% left_join(M, by = "SEQN")

## Pooled weights: 1999-2002 four-year weight / 5; 2003-2018 two-year weight / 10
P <- P %>% mutate(
  wt_pooled = case_when(cycle %in% c(1, 2) & !is.na(wt4) ~ wt4 / 5, !is.na(wt2) ~ wt2 / 10, TRUE ~ NA_real_),
  wt_fast_pooled = case_when(cycle %in% c(1, 2) & !is.na(wtsaf4) ~ wtsaf4 / 5, !is.na(wtsaf2) ~ wtsaf2 / 10, TRUE ~ NA_real_),
  race_eth = factor(case_when(race == 3 ~ "Non-Hispanic White", race == 4 ~ "Non-Hispanic Black",
    race == 1 ~ "Mexican American", race == 2 ~ "Other Hispanic", race == 5 ~ "Other / Multiracial",
    TRUE ~ NA_character_), levels = c("Non-Hispanic White", "Non-Hispanic Black", "Mexican American",
    "Other Hispanic", "Other / Multiracial")))

## Eligibility flow
flow <- data.frame(step = integer(), criterion = character(), n = integer())
add <- function(s, c, d) flow <<- rbind(flow, data.frame(step = s, criterion = c, n = nrow(d)))
s <- P;                                            add(0, "All NHANES 1999-2018 participants", s)
s <- s[!is.na(s$age) & s$age >= 30, ];             add(1, "Aged 30 years or older", s)
s <- s[!is.na(s$uacr), ];                          add(2, "Valid UACR", s)
s <- s[!is.na(s$elig) & s$elig == 1, ];            add(3, "Eligible for mortality linkage", s)
s <- s[!is.na(s$egfr) & s$egfr >= 60, ];           add(4, "eGFR >=60 mL/min/1.73 m2", s)
s <- s[!is.na(s$prev_cvd) & s$prev_cvd == 0, ];    add(5, "No self-reported cardiovascular disease", s)
s <- s[!is.na(s$bp_stage), ];                      add(6, "Classifiable BP-treatment category", s)
s <- s[!is.na(s$race_eth) & !is.na(s$sex_female), ]; add(7, "Complete demographics", s)
s <- s[is.na(s$ridexprg) | s$ridexprg != 1, ];     add(8, "Not pregnant", s)
cohort <- droplevels(s)

## Spline basis for age, body-mass index and eGFR (knots fixed on the analytic cohort)
knots_tab <- do.call(rbind, lapply(spline_vars, function(v) {
  k <- as.numeric(quantile(cohort[[v]], c(0.05, 0.35, 0.65, 0.95), na.rm = TRUE))
  b <- rcs_basis(cohort[[v]], k)
  cohort[[nl(v)[1]]] <<- b[, 1]; cohort[[nl(v)[2]]] <<- b[, 2]
  data.frame(variable = v, knot_5 = k[1], knot_35 = k[2], knot_65 = k[3], knot_95 = k[4])
}))

saveRDS(cohort, file.path(paths$data, "cohort.rds"))
write.csv(flow, file.path(paths$tables, "cohort_flow.csv"), row.names = FALSE)
write.csv(knots_tab, file.path(paths$tables, "spline_knots.csv"), row.names = FALSE)
print(flow)
cat("\nAnalytic cohort N =", nrow(cohort), "| all-cause deaths =", sum(cohort$death_allcause),
    "| heart-disease deaths =", sum(cohort$death_hd), "\n")
print(table(cohort$uacr_cat)); print(table(cohort$bp_stage)); print(knots_tab)
