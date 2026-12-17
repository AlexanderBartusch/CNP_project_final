############################################################################
# r11_figure5_absolute_vs_rfr_changes.R
# Revision 1, Science Advances aeh5021 (response to Reviewer 2: absolute vs.
#   relative concentrations)
#
# Description:
#   Figure 5 of the revised manuscript: for the five catchment attributes of
#   Figure 4, the predicted change of the absolute concentrations of rOC, rN
#   and rP (top) and of the Redfield-normalized shares rOC_RFR, rN_RFR and
#   rP_RFR (bottom), from the 5th to the 95th percentile of the attribute,
#   in percent of the value at the 5th percentile. Bar plots in the same style
#   as Figure 1 (r10).
#   Both rows come from partial dependence on the same grid (5th to 95th
#   percentile): absolute concentrations from p_30a, Redfield-normalized shares
#   from p_30. Bars and numbers: change of the mean partial dependence of the
#   five model fits (train-test splits); whiskers: range (min-max) of the change
#   across the five fits.
#
# INPUT:
#   ../output_data/ML_analysis/partial_dependence_plots_abs_conc_supplement/pdp_results_original_scale_average.csv (p_30a)
#   ../output_data/ML_analysis/partial_dependence_plots_paper/pdp_results_original_scale_average.csv (p_30)
#   ../output_data/ML_analysis/partial_dependence_plots_abs_conc_supplement/pdp_absolute_change_summary.csv (r08; attribute ranges in display units)
# OUTPUT:
#   ../figures/figure5_absolute_vs_rfr_changes.png / .pdf
#   ../output_data/ML_analysis/figure5_absolute_vs_rfr_changes.csv (values shown in the figure)
# Run (after r08): cd R && Rscript r11_figure5_absolute_vs_rfr_changes.R
############################################################################

suppressPackageStartupMessages({ library(tidyverse); library(cowplot) })
if (!interactive()) pdf(NULL)   # no Rplots.pdf

ml_dir <- "../output_data/ML_analysis"
features <- c(ppd_pk_uav = "Population\ndensity", hdi_ix_sav = "Human\ndevelopment index",   # names as in Figure 3
              wet_pc_ug2 = "Wetland\nextent", swc_pc_uyr = "Soil water\ncontent",
              pet_mm_uyr = "Potential\nevapotranspiration")
units <- c(ppd_pk_uav = "people km⁻²", hdi_ix_sav = "", wet_pc_ug2 = "%", swc_pc_uyr = "%", pet_mm_uyr = "mm y⁻¹")

# partial dependence of each of the five fits at the 5th and 95th percentile (common grid of the five fits)
per_fit <- function(file, recode_map) {
  d <- read.csv(file) %>% filter(feature_name %in% names(features), var %in% names(recode_map))
  ends <- d %>% group_by(feature_name, nrand) %>%
    summarise(lo = min(feature_val), hi = max(feature_val), .groups = "drop") %>%
    group_by(feature_name) %>% summarise(lo = max(lo), hi = min(hi), .groups = "drop")
  d %>% left_join(ends, by = "feature_name") %>% group_by(feature_name, var, nrand) %>%
    summarise(low = approx(feature_val, partial_dep, xout = first(lo), ties = mean)$y,
              high = approx(feature_val, partial_dep, xout = first(hi), ties = mean)$y, .groups = "drop") %>%
    mutate(var = recode_map[var])
}
# change (%) of the mean partial dependence, and range of the change across the five fits
summ <- function(pf) pf %>% group_by(feature_name, var) %>%
  summarise(change_pct = 100 * (mean(high) - mean(low)) / mean(low),
            change_min = min(100 * (high - low) / low), change_max = max(100 * (high - low) / low), .groups = "drop")

res <- bind_rows(
  summ(per_fit(file.path(ml_dir, "partial_dependence_plots_abs_conc_supplement/pdp_results_original_scale_average.csv"),
               c(median_DOC_TOC_bioav = "rOC", median_DIN = "rN", median_SRP = "rP"))) %>% mutate(type = "absolute"),
  summ(per_fit(file.path(ml_dir, "partial_dependence_plots_paper/pdp_results_original_scale_average.csv"),
               c(c_imbal = "rOC", n_imbal = "rN", p_imbal = "rP"))) %>% mutate(type = "Redfield-normalized"))
ranges <- read.csv(file.path(ml_dir, "partial_dependence_plots_abs_conc_supplement/pdp_absolute_change_summary.csv")) %>%
  distinct(feature_name, x_low, x_high)   # 5th and 95th percentile in display units (r08)
res <- res %>% left_join(ranges, by = "feature_name") %>%
  mutate(feature_name = factor(feature_name, levels = names(features)), var = factor(var, levels = c("rOC", "rN", "rP"))) %>%
  arrange(type, feature_name, var)
write.csv(res, file.path(ml_dir, "figure5_absolute_vs_rfr_changes.csv"), row.names = FALSE)
print(res %>% mutate(across(starts_with("change"), ~ round(.x, 1))), n = Inf)

cols <- c(rOC = "#DAA520", rN = "#006400", rP = "#4169E1")   # as Figures 1, 2 and 4
dark <- c(rOC = "#9C7A12", rN = "#006400", rP = "#4169E1")   # text colour (darker goldenrod)
fs <- 7
fmt_x <- function(v) format(signif(v, 3), big.mark = ",", scientific = FALSE, trim = TRUE)

# one bar panel; bars start at 0 (no change), same y axis for all panels
panel <- function(f, type, first) {
  d <- res %>% filter(feature_name == f, type == !!type) %>%
    mutate(txt = ifelse(abs(change_pct) < 0.5, "±0", sprintf("%+.0f", change_pct)),
           ytxt = ifelse(change_pct >= 0, change_max, change_min), vj = ifelse(change_pct >= 0, -0.4, 1.4))
  xlab <- if (type == "absolute") c("rOC", "rN", "rP") else c(expression(rOC[RFR]), expression(rN[RFR]), expression(rP[RFR]))
  ylab <- if (type == "absolute") "Concentration\nchange (%)" else "Redfield-normalized\nshare change (%)"
  p <- ggplot(d, aes(var, change_pct, fill = var)) +
    geom_hline(yintercept = 0, colour = "black", linewidth = 0.3) +
    geom_col(width = 0.6) +
    geom_errorbar(aes(ymin = change_min, ymax = change_max), width = 0.2, linewidth = 0.3) +
    geom_text(aes(y = ytxt, label = txt, colour = var, vjust = vj), size = 2.2, fontface = "bold") +
    scale_fill_manual(values = cols, guide = "none") + scale_colour_manual(values = dark, guide = "none") +
    scale_x_discrete(labels = xlab) +
    scale_y_continuous(limits = c(-70, 95), breaks = seq(-50, 75, 25), expand = c(0, 0)) +
    labs(x = NULL, y = if (first) ylab else NULL) +
    theme_classic(base_size = fs) +
    theme(axis.text.x = element_text(colour = dark, size = fs), axis.line.x = element_blank(),
          axis.ticks.length.x = unit(4, "pt"), axis.ticks.x = element_line(linewidth = 0.4),
          plot.title = element_text(face = "bold", size = fs - 0.5, lineheight = 0.9),
          plot.subtitle = element_text(colour = "grey30", size = fs - 1),
          plot.margin = margin(4, 3, 2, 2))
  if (!first) p <- p + theme(axis.text.y = element_blank())   # same scale: y numbers only in the first column
  if (type == "absolute") {
    r <- d %>% slice(1)
    p <- p + labs(title = paste0(letters[match(f, names(features))], "   ", sub("\n", "\n     ", features[f])),
                  subtitle = paste(fmt_x(r$x_low), "→", fmt_x(r$x_high), units[f]))
  }
  p
}

out_dir <- "../figures"; dir.create(out_dir, showWarnings = FALSE)
ylab_w <- 0.30   # extra width of the first column for the y-axis titles and numbers
cols_fig <- lapply(seq_along(features), function(i) {
  f <- names(features)[i]
  plot_grid(panel(f, "absolute", i == 1), panel(f, "Redfield-normalized", i == 1), ncol = 1, rel_heights = c(1.18, 1))
})
fig <- plot_grid(plotlist = cols_fig, nrow = 1, rel_widths = c(1 + ylab_w, rep(1, length(features) - 1)))
for (ext in c("png", "pdf"))
  ggplot2::ggsave(file.path(out_dir, paste0("figure5_absolute_vs_rfr_changes.", ext)), fig, width = 15, height = 7.5,
                  units = "cm", dpi = 300, bg = "white", device = if (ext == "pdf") cairo_pdf else "png")
cat("written", file.path(out_dir, "figure5_absolute_vs_rfr_changes.png/.pdf"), "\n")
