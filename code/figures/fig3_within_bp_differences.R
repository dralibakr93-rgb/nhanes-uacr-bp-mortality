# Figure 3: within-BP-group 10-year absolute risk differences (ARD) for low-grade UACR elevation and
# albuminuria versus normal UACR in the same BP-treatment group, with hazard ratios, and the overall
# Model 3 estimates with the contrast-specific BP-treatment-by-UACR interaction P values.
# Dashed lines mark the overall ARDs. Reads within_bp_contrasts.csv, standardized_risk_by_uacr.csv,
# models_allcause.csv and bp_uacr_interaction_test.csv.

source("code/00_setup.R")
suppressPackageStartupMessages({ library(ggplot2); library(ragg) })
w  <- read.csv(file.path(paths$tables, "within_bp_contrasts.csv"))
sr <- read.csv(file.path(paths$tables, "standardized_risk_by_uacr.csv")); sr <- sr[sr$horizon_years == 10, ][2:3, ]
m3 <- read.csv(file.path(paths$tables, "models_allcause.csv")); m3 <- m3[m3$model == "M3", ]
it <- read.csv(file.path(paths$tables, "bp_uacr_interaction_test.csv"))
parse_ci <- function(x) as.numeric(regmatches(x, gregexpr("[0-9.]+", x))[[1]][1:3])

bp_order  <- c("Non-elevated BP", "Elevated BP", "Stage 1 hypertension", "Stage 2 hypertension",
               "Treated - Controlled", "Treated - Uncontrolled")
bp_labels <- c("Non-elevated BP", "Elevated BP", "Untreated stage 1 HTN", "Untreated stage 2 HTN",
               "Treated-controlled HTN", "Treated-uncontrolled HTN")
grp <- c("Low-grade (10-29 mg/g) vs normal", "Albuminuria (\u226530 mg/g) vs normal")
pal <- setNames(c("#E99225", "#C0392B"), grp)

d <- data.frame(row = 8 - match(w$bp_category, bp_order),
                group = ifelse(grepl("^Low-grade", w$comparison), grp[1], grp[2]),
                ard = w$ARD_percentage_points, lo = w$ARD_lower, hi = w$ARD_upper,
                hr = w$HR, hr_lo = w$HR_lower, hr_hi = w$HR_upper, overall = FALSE, p_int = "")
hr_ov <- rbind(parse_ci(m3$lowgrade), parse_ci(m3$albuminuria))
d <- rbind(d, data.frame(row = 1, group = grp, ard = sr$ARD_percentage_points, lo = sr$ARD_lower,
                         hi = sr$ARD_upper, hr = hr_ov[, 1], hr_lo = hr_ov[, 2], hr_hi = hr_ov[, 3],
                         overall = TRUE, p_int = sprintf("%.2f", it$p[2:3])))
d$group <- factor(d$group, levels = grp)
d$y <- d$row + ifelse(d$group == grp[1], 0.2, -0.2)
d$ard_text <- sprintf("%+.1f (%.1f to %.1f)", d$ard, d$lo, d$hi)
d$hr_text  <- sprintf("%.2f (%.2f-%.2f)", d$hr, d$hr_lo, d$hr_hi)
xmin <- floor(min(d$lo)) - 0.5; xmax_plot <- 9
x_ard <- 9.6; x_hr <- 13.6; x_p <- 17.0
bands <- data.frame(y = c(7, 5, 3))

fig <- ggplot(d, aes(ard, y, colour = group)) +
  geom_rect(data = bands, aes(xmin = xmin, xmax = xmax_plot, ymin = y - 0.5, ymax = y + 0.5),
            inherit.aes = FALSE, fill = "grey96", colour = NA) +
  annotate("rect", xmin = xmin, xmax = xmax_plot, ymin = 0.5, ymax = 1.5, fill = "grey90") +
  geom_hline(yintercept = 1.5, colour = "grey45", linewidth = 0.5) +
  geom_vline(xintercept = 0, colour = "grey30", linewidth = 0.7) +
  geom_vline(data = d[d$overall, ], aes(xintercept = ard, colour = group), linetype = "dashed",
             linewidth = 0.5, alpha = 0.7, show.legend = FALSE) +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = 0, linewidth = 1.0) +
  geom_point(data = d[!d$overall, ], size = 3.7) +
  geom_point(data = d[d$overall, ], size = 5.4, shape = 18) +
  geom_text(aes(x = x_ard, label = ard_text), hjust = 0, size = 3.9, colour = "grey15") +
  geom_text(aes(x = x_hr, label = hr_text), hjust = 0, size = 3.9, colour = "grey15") +
  geom_text(aes(x = x_p, label = p_int), hjust = 0, size = 3.9, colour = "grey15") +
  annotate("text", x = c(x_ard, x_hr, x_p), y = 7.85, hjust = 0, vjust = 0.5, fontface = "bold", size = 3.9,
           colour = "grey20", lineheight = 0.9,
           label = c("ARD, pp (95% CI)", "HR (95% CI)", "P for\ninteraction")) +
  scale_colour_manual(values = pal, name = NULL) +
  scale_y_continuous(breaks = 7:1, labels = c(bp_labels, "Overall"), limits = c(0.45, 8.25), expand = c(0, 0)) +
  scale_x_continuous(breaks = seq(-2, 8, 2), limits = c(xmin, 19.2), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(x = "Adjusted 10-year absolute risk difference versus normal UACR (percentage points)", y = NULL) +
  theme_minimal(base_size = 12.5, base_family = "Helvetica") +
  theme(panel.grid = element_blank(), axis.text.y = element_text(size = 12, colour = "grey8"),
        axis.text.x = element_text(size = 11, colour = "grey15"),
        axis.title.x = element_text(size = 11.3, hjust = 0.12), legend.position = "bottom",
        legend.text = element_text(size = 11.3), plot.background = element_rect(fill = "white", colour = NA),
        plot.margin = margin(10, 14, 6, 6))
for (ext in c("pdf", "png", "tiff")) {
  dev <- switch(ext, pdf = grDevices::cairo_pdf, png = agg_png, tiff = agg_tiff)
  args <- list(filename = file.path(paths$figures, paste0("Figure_3.", ext)), plot = fig,
               width = 12.2, height = 6.8, device = dev, bg = "white")
  if (ext != "pdf") args$dpi <- if (ext == "tiff") 600 else 300
  if (ext == "tiff") args$compression <- "lzw"
  do.call(ggsave, args)
}
