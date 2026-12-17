###############################################################################
# r07_figure3_pdp_ternary.R
# author: Daniel Graeber, Alexander Bartusch
# last change: 16.12.2026 (revision 1, Science Advances aeh5021; replaces the manual
#   assembly of Figure 3 from the p_31 and r_03 panels; r_03 is in the git history)
#
# Description:
#   Figure 3 of the manuscript: for the five most important catchment attributes
#   (population density, human development index, wetland extent, soil water content,
#   potential evapotranspiration):
#   left:  partial dependence of the Redfield-normalized shares rOC_RFR, rN_RFR and rP_RFR
#          (%); thin dashed lines = five model fits (train-test splits), broad solid
#          line = model fit 0; grey density = distribution of the attribute
#   right: ternary plot of the marginal, catchment-specific effects (black arrows, model
#          fit 0, from the minimum to the maximum of the attribute); yellow arrow = mean
#          predicted shares of catchments with the lowest 10 % -> highest 10 % of the
#          attribute; red arrow = same for the observed shares
#   Abbreviations: rOC = reactive organic carbon, rN = reactive nitrogen (DIN),
#   rP = reactive phosphorus (SRP), RFR = Redfield ratio (molar C:N:P = 106:16:1).
#   Arrow computation identical to r_03_ternary_plots_most_important_features.R.
#
# INPUT (from p_30, p_33 and p_17/Zenodo):
#   ../output_data/ML_analysis/partial_dependence_plots_paper/pdp_results_original_scale_average.csv
#   ../output_data/ML_analysis/partial_dependence_plots_paper/individual_pdp_values_original_scale_min_max.csv
#   ../output_data/ML_analysis/predicted_data/predicted_cnp_all_catchments_and_models.csv
#   ../output_data/input_ML_learning/median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv
#
# OUTPUT: ../figures/figure3_pdp_ternary.png / .pdf
#
# Run from the R folder: cd R && Rscript r07_figure3_pdp_ternary.R
#   R packages: tidyverse, ggtern, cowplot
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(ggtern)
  library(cowplot)
})
if (!interactive()) pdf(NULL)

pdp_dir <- "../output_data/ML_analysis/partial_dependence_plots_paper"
out_dir <- "../figures"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

pdp  <- read.csv(file.path(pdp_dir, "pdp_results_original_scale_average.csv"))
ice  <- read.csv(file.path(pdp_dir, "individual_pdp_values_original_scale_min_max.csv"))
pred <- read.csv("../output_data/ML_analysis/predicted_data/predicted_cnp_all_catchments_and_models.csv")
obs  <- read.csv("../output_data/input_ML_learning/median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv")

fs <- 8   # base font size (pt) at 18 cm figure width

col_c <- "#DAA520"; col_n <- "#006400"; col_p <- "#4169E1"   # rOC, rN, rP (as p_31 / r_03)
var_col <- c(c_imbal = col_c, n_imbal = col_n, p_imbal = col_p)

features <- c("ppd_pk_uav", "hdi_ix_sav", "wet_pc_ug2", "swc_pc_uyr", "pet_mm_uyr")
x_labels <- list(
  ppd_pk_uav = "Population density (people km\u207B\u00B2)",
  hdi_ix_sav = "Human development index (-)",
  wet_pc_ug2 = "Wetland extent (%)",
  swc_pc_uyr = "Soil water content (%)",
  pet_mm_uyr = "Potential evapotranspiration (mm y\u207B\u00B9)")
x_scale <- c(ppd_pk_uav = 1, hdi_ix_sav = 1 / 1000, wet_pc_ug2 = 1, swc_pc_uyr = 1, pet_mm_uyr = 1)  # HDI stored x 1000

# --- partial dependence panel (axis break between rN and rOC/rP, as p_31) ----------
pdp_panel <- function(feat) {
  d <- pdp %>% filter(feature_name == feat) %>%
    mutate(x = feature_val * x_scale[[feat]], y = 100 * partial_dep,
           fit0 = nrand == 0, grp = paste(var, nrand))
  xr <- range(d$x)
  xs <- obs[[feat]] * x_scale[[feat]]
  base <- function(dd, ylim, breaks, bottom) {
    ggplot(dd, aes(x, y, colour = var, group = grp)) +
      geom_line(data = filter(dd, !fit0), linetype = "dashed", linewidth = 0.3, alpha = 0.35) +
      geom_line(data = filter(dd, fit0), linewidth = 0.6) +
      scale_colour_manual(values = var_col, guide = "none") +
      scale_y_continuous(breaks = breaks) +
      coord_cartesian(xlim = xr, ylim = ylim, expand = FALSE, clip = "off") +
      labs(x = if (bottom) x_labels[[feat]] else NULL, y = NULL) +
      theme_classic(base_size = fs) +
      theme(axis.text = element_text(colour = "black", size = fs),
            axis.title.x = element_text(size = fs),
            plot.margin = margin(0, 9, 0, 2))
  }
  # slanted break mark on the y axis (as the matplotlib markers in p_31)
  break_mark <- function(y) annotation_custom(
    grid::segmentsGrob(x0 = unit(-3, "pt"), y0 = unit(-2, "pt"), x1 = unit(3, "pt"), y1 = unit(2, "pt"),
                       gp = grid::gpar(lwd = 0.8)),
    xmin = -Inf, xmax = -Inf, ymin = y, ymax = y)
  p_top <- base(filter(d, var == "n_imbal"), c(67, 82), c(70, 75, 80), FALSE) +
    theme(axis.line.x = element_blank(), axis.ticks.x = element_blank(), axis.text.x = element_blank(),
          plot.margin = margin(0, 9, 2, 2)) +     # gap between the two y-axis parts
    break_mark(-Inf)
  p_bot <- base(filter(d, var != "n_imbal"), c(2, 27), c(5, 10, 15, 20, 25), TRUE) +
    theme(plot.margin = margin(2, 9, 0, 2)) +
    break_mark(Inf)
  p_den <- ggplot(data.frame(x = xs), aes(x)) +
    geom_density(bw = sd(xs) * length(xs)^(-1/5), fill = "lightgrey", colour = "black", linewidth = 0.3) +   # Scott bandwidth (sd x n^-1/5), as the matplotlib violinplot in p_31
    coord_cartesian(xlim = xr, expand = FALSE) +
    theme_void() + theme(plot.margin = margin(2, 9, 1, 2))
  g <- plot_grid(p_den, p_top, p_bot, ncol = 1, align = "v", axis = "lr",
                 rel_heights = c(0.3, 0.42, 1))
  ggdraw() + draw_plot(g, x = 0.08, width = 0.92) +
    draw_label("Partial dependence (%)", x = 0.03, y = 0.47, angle = 90, size = fs)
}

# --- ternary panel (arrow computation as r_03) --------------------------------------
pred0 <- pred %>% filter(nrand == 0) %>% select(HYBAS_ID, comp, preds) %>%
  pivot_wider(names_from = comp, values_from = preds) %>% mutate(HYBAS_ID = as.numeric(HYBAS_ID))
zone_lines <- list(
  geom_path(data = data.frame(x = c(0.2, 0.2), y = c(0.8, 0.0), z = c(0.0, 0.8)),
            aes(x, y, z), colour = "black", linetype = "dashed", linewidth = 0.25, inherit.aes = FALSE),
  geom_path(data = data.frame(x = c(0.0, 0.8), y = c(0.8, 0.0), z = c(0.2, 0.2)),
            aes(x, y, z), colour = "black", linetype = "dashed", linewidth = 0.25, inherit.aes = FALSE),
  geom_path(data = data.frame(x = c(0.8, 0.0), y = c(0.2, 0.2), z = c(0.0, 0.8)),
            aes(x, y, z), colour = "black", linetype = "dashed", linewidth = 0.25, inherit.aes = FALSE))

tern_panel <- function(feat) {
  q <- quantile(obs[[feat]], c(0.1, 0.9))
  lo <- obs[[feat]] <= q[1]; hi <- obs[[feat]] >= q[2]
  mean_obs <- bind_rows(obs[lo, ] %>% summarise(across(c(c_imbal, n_imbal, p_imbal), mean)),
                        obs[hi, ] %>% summarise(across(c(c_imbal, n_imbal, p_imbal), mean)))
  mean_pred <- bind_rows(pred0 %>% filter(HYBAS_ID %in% obs$HYBAS_ID[lo]) %>%
                           summarise(across(c(c_imbal, n_imbal, p_imbal), ~ mean(.x, na.rm = TRUE))),
                         pred0 %>% filter(HYBAS_ID %in% obs$HYBAS_ID[hi]) %>%
                           summarise(across(c(c_imbal, n_imbal, p_imbal), ~ mean(.x, na.rm = TRUE))))
  arrow_seg <- function(m, colour) {
    geom_segment(data = data.frame(x = m$p_imbal[1], y = m$c_imbal[1], z = m$n_imbal[1],
                                   xend = m$p_imbal[2], yend = m$c_imbal[2], zend = m$n_imbal[2]),
                 aes(x = x, y = y, z = z, xend = xend, yend = yend, zend = zend),
                 arrow = arrow(length = unit(0.12, "cm")), colour = colour, linewidth = 0.5,
                 inherit.aes = FALSE)
  }
  td <- ice %>% filter(nrand == 0, feature == feat) %>%
    group_by(catch_ind) %>%
    mutate(dist = sqrt((c_imbal[1] - c_imbal[2])^2 + (n_imbal[1] - n_imbal[2])^2 +
                         (p_imbal[1] - p_imbal[2])^2)) %>%
    arrange(feature_val, .by_group = TRUE) %>%
    mutate(xend = lead(p_imbal), yend = lead(c_imbal), zend = lead(n_imbal)) %>%
    ungroup() %>% filter(!is.na(xend)) %>%
    mutate(dist = scales::rescale(dist, to = c(0.1, 1)))
  ggtern(td, aes(x = p_imbal, y = c_imbal, z = n_imbal)) +
    zone_lines +
    geom_segment(aes(xend = xend, yend = yend, zend = zend, alpha = dist, linewidth = dist),
                 colour = "black", arrow = arrow(type = "open", length = unit(0.05, "inches"))) +
    scale_alpha_continuous(range = c(0.1, 1), guide = "none") +
    scale_linewidth_continuous(range = c(0.05, 0.5), guide = "none") +
    geom_point(data = data.frame(x = 1/3, y = 1/3, z = 1/3), aes(x = x, y = y, z = z),
               size = 0.8, colour = "black", inherit.aes = FALSE) +
    arrow_seg(mean_obs, "red") + arrow_seg(mean_pred, "yellow") +
    Tlab("") + Llab("") + Rlab("") +
    # double braces: ggplot2 4 passes ternary labels through cli ({x} = code); "{{" prints "{"
    Tarrowlab("rOC$_{{RFR}}$ (%)") + Larrowlab("rP$_{{RFR}}$ (%)") + Rarrowlab("rN$_{{RFR}}$ (%)") +
    theme_bw(base_size = fs) + theme_showarrows() + theme_latex(TRUE) + theme_nogrid() +
    theme(tern.axis.line.T = element_line(colour = col_c, linewidth = 0.5),
          tern.axis.line.L = element_line(colour = col_p, linewidth = 0.5),
          tern.axis.line.R = element_line(colour = col_n, linewidth = 0.5),
          tern.axis.text.T = element_text(colour = col_c, size = fs),
          tern.axis.text.L = element_text(colour = col_p, size = fs, angle = 60),
          tern.axis.text.R = element_text(colour = col_n, size = fs, angle = -60),
          tern.axis.arrow.text.T = element_text(colour = col_c, size = fs + 1),
          tern.axis.arrow.text.L = element_text(colour = col_p, size = fs + 1),
          tern.axis.arrow.text.R = element_text(colour = col_n, size = fs + 1, vjust = 0.15),
          tern.axis.arrow = element_line(colour = NA),     # axis titles only, no arrow lines
          tern.axis.arrow.sep = 0.17, tern.axis.vshift = 0.06,
          tern.axis.ticks = element_line(colour = NA),
          tern.panel.background = element_rect(fill = "white", colour = NA),
          panel.border = element_blank(), plot.margin = margin(0, 0, 0, 0))
}

# --- assemble -------------------------------------------------------------------------
panel <- function(feat, letter) {
  plot_grid(pdp_panel(feat), ggtern::ggplotGrob(tern_panel(feat)), ncol = 2,
            rel_widths = c(0.52, 0.48), labels = letter, label_size = fs + 5, label_x = 0, label_y = 1)
}
pa <- panel("ppd_pk_uav", "a."); pb <- panel("hdi_ix_sav", "b."); pc <- panel("wet_pc_ug2", "c.")
pd <- panel("swc_pc_uyr", "d."); pe <- panel("pet_mm_uyr", "e.")

legend_plot <- ggplot(data.frame(v = factor(c("n_imbal", "p_imbal", "c_imbal"),
                                            levels = c("n_imbal", "p_imbal", "c_imbal")), x = 1, y = 1),
                      aes(x, y, colour = v)) + geom_line(linewidth = 0.8) +
  scale_colour_manual(values = var_col, name = NULL,
                      labels = c(n_imbal = expression(rN[RFR] ~ "(%)"), p_imbal = expression(rP[RFR] ~ "(%)"),
                                 c_imbal = expression(rOC[RFR] ~ "(%)"))) +
  theme_void(base_size = fs) +
  theme(legend.position = "top", legend.text = element_text(size = fs + 2),
        legend.key.width = unit(1, "cm"))
leg <- get_plot_component(legend_plot, "guide-box-top", return_all = TRUE)

left  <- plot_grid(pa, pb, pc, ncol = 1)
right <- plot_grid(pd, pe, NULL, ncol = 1)
fig <- plot_grid(leg, plot_grid(left, right, ncol = 2), ncol = 1, rel_heights = c(0.04, 1))

for (ext in c("png", "pdf"))
  ggplot2::ggsave(file.path(out_dir, paste0("figure3_pdp_ternary.", ext)), fig,
                  width = 18, height = 14, units = "cm", dpi = 400, bg = "white")
cat("written", file.path(out_dir, "figure3_pdp_ternary.png/.pdf"), "\n")
