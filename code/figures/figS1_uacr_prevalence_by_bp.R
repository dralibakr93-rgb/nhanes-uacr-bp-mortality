# Figure S1: survey-weighted distribution of UACR categories within each BP-treatment group.
# Output data: uacr_prevalence_by_bp.csv

source("code/00_setup.R")
suppressPackageStartupMessages({ library(ggplot2); library(ragg) })
cohort <- read_cohort()
design <- make_design(cohort)
prev <- svyby(~uacr_cat, ~bp_stage, design, svymean)
est <- as.data.frame(prev)
long <- do.call(rbind, lapply(levels(cohort$uacr_cat), function(u) {
  col <- paste0("uacr_cat", u)
  data.frame(bp_stage = est$bp_stage, uacr_cat = u, percent = 100 * est[[col]],
             se = 100 * est[[paste0("se.", col)]])
}))
long$n <- as.vector(table(cohort$bp_stage, cohort$uacr_cat)[cbind(match(long$bp_stage, levels(cohort$bp_stage)),
                                                                 match(long$uacr_cat, levels(cohort$uacr_cat)))])
write.csv(long, file.path(paths$tables, "uacr_prevalence_by_bp.csv"), row.names = FALSE)

bp_labels <- c("Non-elevated BP" = "Non-elevated BP", "Elevated BP" = "Elevated BP",
               "Stage 1 hypertension" = "Untreated stage 1 HTN", "Stage 2 hypertension" = "Untreated stage 2 HTN",
               "Treated - Controlled" = "Treated-controlled HTN", "Treated - Uncontrolled" = "Treated-uncontrolled HTN")
short <- c("Normal (<10 mg/g)", "Low-grade (10-29 mg/g)", "Albuminuria (\u226530 mg/g)")
long$uacr_short <- factor(short[match(long$uacr_cat, levels(cohort$uacr_cat))], levels = rev(short))
long$bp_label <- factor(bp_labels[long$bp_stage], levels = rev(bp_labels))
fig <- ggplot(long, aes(x = percent, y = bp_label, fill = uacr_short)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f", percent)), position = position_stack(vjust = 0.5), size = 3.2,
            colour = ifelse(long$uacr_short == short[1], "black", "white")) +
  scale_fill_manual(values = setNames(c("#B2182B", "#E08E2A", "#C9D6EA"), rev(short)), breaks = short, name = NULL) +
  scale_x_continuous(limits = c(0, 100.5), expand = c(0, 0)) +
  labs(x = "Survey-weighted percentage of participants", y = NULL) +
  theme_classic(base_size = 12, base_family = "Helvetica") +
  theme(legend.position = "top", axis.text = element_text(colour = "black"))
ggsave(file.path(paths$figures, "Figure_S1.pdf"), fig, width = 8.5, height = 4.8, device = grDevices::pdf)
ggsave(file.path(paths$figures, "Figure_S1.png"), fig, width = 8.5, height = 4.8, dpi = 300, device = agg_png, bg = "white")
ggsave(file.path(paths$figures, "Figure_S1.tiff"), fig, width = 8.5, height = 4.8, dpi = 300, device = agg_tiff,
       compression = "lzw", bg = "white")
