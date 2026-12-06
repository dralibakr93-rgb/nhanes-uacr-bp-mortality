# Writes the analytic cohort as a plain CSV with readable variable names and labelled
# categories, plus a data dictionary. Input: data/analytic/cohort.rds (03_derive_cohort.R).
source("code/00_setup.R")

d <- readRDS(file.path(paths$data, "cohort.rds"))

yes_no <- function(x) ifelse(is.na(x), NA_character_, ifelse(as.logical(x), "Yes", "No"))

cycles <- c("1999-2000", "2001-2002", "2003-2004", "2005-2006", "2007-2008",
            "2009-2010", "2011-2012", "2013-2014", "2015-2016", "2017-2018")
education <- c("Less than 9th grade", "9th-11th grade", "High school graduate or GED",
               "Some college or associate degree", "College graduate or above")
bp_groups <- c("Non-elevated BP" = "Non-elevated BP",
               "Elevated BP" = "Elevated BP",
               "Stage 1 hypertension" = "Untreated stage 1 hypertension",
               "Stage 2 hypertension" = "Untreated stage 2 hypertension",
               "Treated - Controlled" = "Treated-controlled hypertension",
               "Treated - Uncontrolled" = "Treated-uncontrolled hypertension")
uacr_groups <- c("Normal", "Low-grade elevation", "Albuminuria")
causes <- c("001" = "Heart disease", "002" = "Cancer", "003" = "Chronic lower respiratory disease",
            "004" = "Unintentional injuries", "005" = "Cerebrovascular disease",
            "006" = "Alzheimer disease", "007" = "Diabetes", "008" = "Influenza and pneumonia",
            "009" = "Kidney disease", "010" = "All other causes")

out <- data.frame(
  seqn = d$SEQN,
  nhanes_cycle = cycles[d$cycle],
  age_years = d$age,
  sex = ifelse(d$sex_female, "Female", "Male"),
  race_ethnicity = as.character(d$race_eth),
  education = education[d$educ],
  income_to_poverty_ratio = d$pir,
  survey_stratum = d$strata,
  survey_psu = d$psu,
  weight_exam_pooled = round(d$wt_pooled, 4),
  weight_fasting_pooled = round(d$wt_fast_pooled, 4),
  systolic_bp_mmhg = round(d$sbp, 1),
  diastolic_bp_mmhg = round(d$dbp, 1),
  antihypertensive_treatment = yes_no(d$on_bp_treat),
  bp_treatment_group = unname(bp_groups[as.character(d$bp_stage)]),
  bp_treatment_group_questionnaire_only = unname(bp_groups[as.character(d$bp_stage_bpq)]),
  serum_creatinine_mg_dl = round(d$scr, 4),
  egfr_ml_min_1_73m2 = round(d$egfr, 3),
  urine_albumin_mg_l = d$uma,
  urine_creatinine_mg_dl = round(d$ucr_adj, 3),
  uacr_mg_g = round(d$uacr, 4),
  uacr_category = uacr_groups[as.integer(d$uacr_cat)],
  serum_albumin_g_dl = d$serum_albumin,
  hba1c_percent = d$hba1c,
  fasting_glucose_mg_dl = d$fpg,
  total_cholesterol_mg_dl = d$tc,
  hdl_cholesterol_mg_dl = d$hdl,
  triglycerides_mg_dl = d$tg,
  ldl_cholesterol_mg_dl = d$ldl,
  crp_mg_l = d$crp_mgL,
  crp_assay = ifelse(d$crp_assay == "hs-CRP", "High-sensitivity", "Standard"),
  bmi_kg_m2 = d$bmi,
  smoking_status = as.character(d$smoking),
  diabetes = yes_no(d$dm_main),
  diabetes_including_fasting_glucose = yes_no(d$dm_fasting),
  dyslipidemia = yes_no(d$dyslipidemia_main),
  dyslipidemia_including_fasting_lipids = yes_no(d$dyslipidemia_fasting),
  lipid_lowering_medication = yes_no(d$on_lipid_lowering),
  antiplatelet_medication = yes_no(d$on_antiplatelet_rx),
  albuminuria_lowering_medication = yes_no(d$rx_uacr),
  follow_up_years = round(d$ftime_years, 4),
  death_all_cause = d$death_allcause,
  death_heart_disease = d$death_hd,
  underlying_cause_of_death = ifelse(d$death_allcause == 1, unname(causes[d$ucod_leading]), NA_character_),
  stringsAsFactors = FALSE
)
stopifnot(nrow(out) == 29990, sum(out$death_all_cause) == 3446, !anyNA(out$bp_treatment_group),
          !anyNA(out$uacr_category), all(table(out$uacr_category)[uacr_groups] == table(d$uacr_cat)))

write.csv(out, file.path(paths$data, "nhanes_uacr_analytic_cohort.csv"), row.names = FALSE, na = "")

dictionary <- read.csv(text = '
variable,description,units_or_values,nhanes_source
seqn,NHANES respondent sequence number (links to the public NHANES files),integer,SEQN
nhanes_cycle,NHANES survey cycle,1999-2000 to 2017-2018,SDDSRVYR
age_years,Age at examination,years,RIDAGEYR
sex,Sex,Male; Female,RIAGENDR
race_ethnicity,Self-reported race and ethnicity,Non-Hispanic White; Non-Hispanic Black; Mexican American; Other Hispanic; Other / Multiracial,RIDRETH1
education,Highest education level (adults 20 years or older),5 levels,DMDEDUC2
income_to_poverty_ratio,Family income-to-poverty ratio,0 to 5 (capped at 5),INDFMPIR
survey_stratum,Masked variance pseudo-stratum,integer,SDMVSTRA
survey_psu,Masked variance pseudo-PSU,integer,SDMVPSU
weight_exam_pooled,Examination weight pooled across 1999-2018 (four-year weight / 5 for 1999-2002; two-year weight / 10 for 2003-2018),weight,WTMEC4YR; WTMEC2YR
weight_fasting_pooled,Fasting-subsample weight pooled across 1999-2018 (same rule); blank outside the fasting subsample,weight,WTSAF4YR; WTSAF2YR
systolic_bp_mmhg,Mean systolic blood pressure of the second and later readings (at least 2 readings required),mmHg,BPXSY1-BPXSY4
diastolic_bp_mmhg,Mean diastolic blood pressure of the second and later readings (at least 2 readings required),mmHg,BPXDI1-BPXDI4
antihypertensive_treatment,Antihypertensive treatment by questionnaire or prescription record,Yes; No,BPQ020; BPQ040A; BPQ050A; RXDDRUG
bp_treatment_group,BP-treatment group (2017 ACC/AHA thresholds),6 groups,derived
bp_treatment_group_questionnaire_only,BP-treatment group with treatment defined by questionnaire only (sensitivity analysis),6 groups,derived
serum_creatinine_mg_dl,Serum creatinine after NHANES-recommended calibration (1999-2000 and 2005-2006),mg/dL,LBXSCR; LBDSCR
egfr_ml_min_1_73m2,Estimated GFR (2021 race-free CKD-EPI creatinine equation),mL/min/1.73 m2,derived
urine_albumin_mg_l,Urine albumin,mg/L,URXUMA
urine_creatinine_mg_dl,Urine creatinine (1999-2006 values aligned with the enzymatic method),mg/dL,URXUCR
uacr_mg_g,Urinary albumin-to-creatinine ratio,mg/g,derived
uacr_category,UACR category,Normal (below 10 mg/g); Low-grade elevation (10 to 29 mg/g); Albuminuria (30 mg/g or higher),derived
serum_albumin_g_dl,Serum albumin,g/dL,LBXSAL
hba1c_percent,Glycated hemoglobin,%,LBXGH
fasting_glucose_mg_dl,Fasting plasma glucose (fasting subsample),mg/dL,LBXGLU
total_cholesterol_mg_dl,Total cholesterol,mg/dL,LBXTC
hdl_cholesterol_mg_dl,HDL cholesterol,mg/dL,LBDHDD; LBXHDD; LBDHDL
triglycerides_mg_dl,Triglycerides (fasting subsample),mg/dL,LBXTR
ldl_cholesterol_mg_dl,LDL cholesterol (fasting subsample),mg/dL,LBDLDL
crp_mg_l,C-reactive protein,mg/L,LBXCRP; LBXHSCRP
crp_assay,CRP assay,Standard (1999-2010); High-sensitivity (2015-2018); blank when not measured,derived
bmi_kg_m2,Body-mass index,kg/m2,BMXBMI
smoking_status,Cigarette smoking,Never; Former; Current,SMQ020; SMQ040
diabetes,Diabetes: HbA1c 6.5% or higher or self-reported diagnosis or glucose-lowering medication,Yes; No,derived
diabetes_including_fasting_glucose,Diabetes definition that also uses fasting glucose 126 mg/dL or higher,Yes; No,derived
dyslipidemia,Dyslipidemia: lipid-lowering medication or total cholesterol 240 mg/dL or higher or low HDL cholesterol,Yes; No,derived
dyslipidemia_including_fasting_lipids,Dyslipidemia definition that also uses LDL cholesterol 160 mg/dL or higher or triglycerides 200 mg/dL or higher,Yes; No,derived
lipid_lowering_medication,Lipid-lowering medication in the prescription record,Yes; No,RXDDRUG
antiplatelet_medication,Antiplatelet medication in the prescription record,Yes; No,RXDDRUG
albuminuria_lowering_medication,"ACE inhibitor, angiotensin receptor blocker, aliskiren, mineralocorticoid receptor antagonist or SGLT2 inhibitor in the prescription record",Yes; No,RXDDRUG
follow_up_years,Time from examination to death or 31 December 2019,years,PERMTH_EXM; PERMTH_INT
death_all_cause,Death from any cause through 31 December 2019,1 = died; 0 = alive,MORTSTAT
death_heart_disease,Death from heart disease (NCHS leading-cause group: heart disease),1 = died; 0 = alive or other cause,UCOD_LEADING
underlying_cause_of_death,"Underlying cause of death (NCHS leading-cause groups); for 2015-2018 the public file reports only heart disease, cancer and all other causes; blank if alive",text,UCOD_LEADING
', stringsAsFactors = FALSE)
stopifnot(identical(dictionary$variable, names(out)))
write.csv(dictionary, file.path(paths$data, "data_dictionary.csv"), row.names = FALSE)
