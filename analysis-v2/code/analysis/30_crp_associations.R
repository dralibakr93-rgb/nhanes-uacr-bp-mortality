# Survey-weighted linear models of log(CRP) by UACR category, separately for the standard
# (1999-2010) and high-sensitivity (2015-2018) assays. Output: crp_uacr_associations.csv

source("code/00_setup.R")

cohort <- read_cohort()
cohort$crp_mg_l <- cohort$crp_mgL
cohort$log_crp <- log(cohort$crp_mg_l)

full_design <- make_design(cohort)
crp_association_rows <- list()
for (assay in c("standard CRP", "hs-CRP")) {
  assay_rows <- cohort$crp_assay == assay & !is.na(cohort$log_crp)
  assay_design <- full_design[which(assay_rows), ]
  fit <- quietly(svyglm(
    as.formula(paste0(
      "log_crp ~ uacr_cat + ", paste(model_terms$M3, collapse = " + ")
    )),
    design = assay_design
  ))
  interaction_fit <- quietly(svyglm(
    as.formula(paste0(
      "log_crp ~ uacr_cat * bp_stage + ",
      paste(drop_terms(model_terms$M3, "bp_stage"), collapse = " + ")
    )),
    design = assay_design
  ))
  interaction_p <- quietly(regTermTest(
    interaction_fit, ~uacr_cat:bp_stage
  ))$p
  coefficients <- summary(fit)$coefficients
  indices <- grep("^uacr_cat", rownames(coefficients))
  crp_association_rows[[assay]] <- do.call(rbind, lapply(indices, function(index) {
    beta <- coefficients[index, 1]
    standard_error <- coefficients[index, 2]
    data.frame(
      assay = assay,
      contrast = ifelse(grepl("Low-grade", rownames(coefficients)[index]),
                        "Low-grade vs normal", "Albuminuria vs normal"),
      geometric_mean_ratio = exp(beta),
      # t-based CI with the model's design df, consistent with the P value
      lower = exp(beta - qt(0.975, df.residual(fit)) * standard_error),
      upper = exp(beta + qt(0.975, df.residual(fit)) * standard_error),
      p = coefficients[index, ncol(coefficients)],
      uacr_by_bp_interaction_p = interaction_p,
      stringsAsFactors = FALSE
    )
  }))
}
write.csv(do.call(rbind, crp_association_rows),
          file.path(paths$tables, "crp_uacr_associations.csv"), row.names = FALSE)
