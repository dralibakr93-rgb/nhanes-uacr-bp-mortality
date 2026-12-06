# Figure 4 (all-cause) and Figure S5 (heart disease): adjusted hazard ratio across continuous UACR
# (restricted cubic spline, reference 10 mg/g) above the survey-weighted UACR distribution.
# Reads uacr_spline_curve.csv and continuous_uacr_spline.csv from 18_continuous_uacr_spline.R.

source("code/00_setup.R")
suppressPackageStartupMessages({ library(ggplot2); library(cowplot); library(ragg) })
cohort <- read_cohort()
curve <- read.csv(file.path(paths$tables, "uacr_spline_curve.csv"))
info  <- read.csv(file.path(paths$tables, "continuous_uacr_spline.csv"))
xr <- range(curve$uacr_mg_g)
ticks <- c(2, 3, 5, 10, 30, 100, 300); ticks <- ticks[ticks >= xr[1] & ticks <= xr[2]]
zones <- data.frame(xmin = c(xr[1], 10, 30), xmax = c(10, 30, xr[2]),
                    fill = c("#F5F6F8", "#F8EBDA", "#FBF1EF"),
                    label = c("normal\n(<10)", "low-grade\n(10-29)", "albuminuria\n(\u226530)"))
fmt <- function(h, l, u) sprintf("%.2f (%.2f-%.2f)", h, l, u)

draw <- function(outcome, ylab, colour, file) {
  d <- curve[curve$outcome == outcome, ]; s <- info[info$outcome == outcome, ]
  txt <- paste0("HR per doubling: ", fmt(s$HR_per_doubling, s$lower, s$upper), "\n",
                "HR vs 10 mg/g:\n",
                "  15 mg/g: ", fmt(s$HR_15, s$lower_15, s$upper_15), "\n",
                "  30 mg/g: ", fmt(s$HR_30, s$lower_30, s$upper_30), "\n",
                "  100 mg/g: ", fmt(s$HR_100, s$lower_100, s$upper_100))
  ylim <- c(min(d$lower) * 0.95, max(d$upper) * 1.05)
  top <- ggplot(d, aes(uacr_mg_g)) +
    geom_rect(data = zones, aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = Inf), inherit.aes = FALSE,
              fill = zones$fill) +
    geom_hline(yintercept = 1, linetype = "dashed", colour = "grey45", linewidth = 0.4) +
    geom_vline(xintercept = c(10, 30), linetype = "dashed", colour = "grey45", linewidth = 0.4) +
    geom_ribbon(aes(ymin = lower, ymax = upper), fill = colour, alpha = 0.2) +
    geom_line(aes(y = HR), colour = colour, linewidth = 1.2) +
    annotate("text", x = xr[1] * 1.05, y = ylim[2], label = txt, hjust = 0, vjust = 1, size = 3.1,
             lineheight = 1.05, colour = "grey15") +
    annotate("text", x = sqrt(zones$xmin * zones$xmax), y = ylim[1], label = zones$label,
             size = 2.8, vjust = 0, colour = "grey40", fontface = "italic", lineheight = 0.9) +
    scale_x_log10(breaks = ticks, limits = xr, expand = c(0, 0)) +
    scale_y_log10(limits = ylim) +
    labs(x = NULL, y = ylab) +
    theme_classic(base_size = 12, base_family = "Helvetica") +
    theme(axis.text = element_text(colour = "black"), plot.margin = margin(8, 12, 0, 8))
  w <- cohort$wt_pooled[!is.na(cohort$uacr)]; u <- cohort$uacr[!is.na(cohort$uacr)]
  keep <- u >= xr[1] & u <= xr[2]
  bottom <- ggplot(data.frame(u = u[keep], w = w[keep]), aes(u, weight = w)) +
    geom_histogram(aes(y = after_stat(density)), bins = 45, fill = "grey55", colour = "white", linewidth = 0.2) +
    geom_vline(xintercept = c(10, 30), linetype = "dashed", colour = "grey45", linewidth = 0.4) +
    scale_x_log10(breaks = ticks, limits = xr, expand = c(0, 0)) +
    labs(x = "Urinary albumin-to-creatinine ratio, mg/g", y = "Weighted\ndensity") +
    theme_classic(base_size = 12, base_family = "Helvetica") +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
          axis.text.x = element_text(colour = "black"), plot.margin = margin(0, 12, 8, 8))
  fig <- plot_grid(top, bottom, ncol = 1, rel_heights = c(3, 1), align = "v", axis = "lr")
  ggsave(file.path(paths$figures, paste0(file, ".pdf")), fig, width = 7.5, height = 7, device = grDevices::pdf)
  ggsave(file.path(paths$figures, paste0(file, ".png")), fig, width = 7.5, height = 7, dpi = 300, device = agg_png, bg = "white")
  ggsave(file.path(paths$figures, paste0(file, ".tiff")), fig, width = 7.5, height = 7, dpi = 600,
         device = agg_tiff, compression = "lzw", bg = "white")
}
draw("death_allcause", "Adjusted hazard ratio for all-cause mortality", "#B2182B", "Figure_4")
draw("death_hd", "Adjusted hazard ratio for heart-disease mortality", "#2166AC", "Figure_S5")
