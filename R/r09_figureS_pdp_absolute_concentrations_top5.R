# r09_figureS_pdp_absolute_concentrations_top5.R
#
# Supplementary figure (revision 1, Reviewer 2): partial dependence of the ABSOLUTE
# concentrations of rOC, rN (DIN) and rP (SRP) on the five most important catchment
# attributes of each absolute-concentration model (relative permutation importance, mean
# over five data splits; see Figure 2). Companion to r08, which uses the attributes of Figure 3.
#
# Input (written by python/STEP_D_ML_analysis/2_feature_analysis/p_30b_...ipynb):
#   ../output_data/ML_analysis/partial_dependence_plots_abs_conc_top5_supplement/
#       pdp_results_original_scale_average.csv
#   columns: var, feature_name, nrand, feature_val, partial_dep  (original scale, mg/L)
# Output:
#   ../figures/figureS_pdp_absolute_concentrations_top5.png / .pdf
#   ../output_data/ML_analysis/partial_dependence_plots_abs_conc_top5_supplement/
#       pdp_absolute_change_summary_top5.csv  (mean PDP at the 5th and 95th percentile of each attribute)
#
# Lines: mean over the five data splits; ribbons: range (min-max) over the five splits.
# Each row shows the five most important attributes of that target, in order of importance.
# The y-axis is common within each row (target).
# Run from the R folder: Rscript r09_figureS_pdp_absolute_concentrations_top5.R

suppressPackageStartupMessages({
  library(tidyverse)
  library(cowplot)
})

in_dir <- "../output_data/ML_analysis/partial_dependence_plots_abs_conc_top5_supplement"
imp_dir <- "../output_data/ML_analysis/feature_importances"
pdp <- read.csv(file.path(in_dir, "pdp_results_original_scale_average.csv"))

targets <- c(median_DOC_TOC_bioav = "rOC", median_DIN = "rN", median_SRP = "rP")
cols    <- c(rOC = "#DAA520", rN = "#4169E1", rP = "#006400")   # as the ternary axes of Figure 3

# five most important attributes per target, from the same ranking files as Figure 2
top5 <- lapply(names(targets), function(t) {
  r <- read.csv(file.path(imp_dir, paste0(t, "_gbr"), paste0(t, "_ranking_relative_perm_imp_5splits.csv")))
  head(r$feat_all_5runs[order(r$rank)], 5)
})
names(top5) <- names(targets)
print(top5)

x_labels <- c(
  slp_dg_uav = "Terrain slope\n(°)",
  sgr_dk_sav = "Stream gradient\n(dm km⁻¹)",
  ele_mt_uav = "Elevation\n(m a.s.l.)",
  twi90      = "Topographic wetness\nindex (-)",
  kar_pc_use = "Karst area\n(%)",
  ppd_pk_uav = "Population density\n(people km⁻²)",
  pet_mm_uyr = "Potential evapo-\ntranspiration (mm y⁻¹)",
  crp_pc_use = "Cropland extent\n(%)",
  for_pc_use = "Forest cover\n(%)",
  pre_mm_uyr = "Precipitation\n(mm y⁻¹)",
  gdp_ud_usu = "Gross domestic product\n(billion USD)",
  hdi_ix_sav = "Human development\nindex (-)",
  wet_pc_ug2 = "Wetland extent\n(%)",
  swc_pc_uyr = "Soil water content\n(%)")
# stored units (HydroATLAS): slope in 0.1 degree, HDI x 1000, GDP in USD
x_scale <- c(slp_dg_uav = 0.1, hdi_ix_sav = 1 / 1000, gdp_ud_usu = 1e-9)
sc <- function(f) ifelse(f %in% names(x_scale), x_scale[f], 1)
stopifnot(all(unlist(top5) %in% names(x_labels)))

d <- pdp %>%
  filter(var %in% names(targets)) %>%
  filter(map2_lgl(var, feature_name, ~ .y %in% top5[[.x]])) %>%
  mutate(target = factor(targets[var], levels = targets),
         x = feature_val * sc(feature_name))

# the five splits share the grid only approximately (grid from each training set): interpolate
# each split onto a common grid per target and attribute before averaging
summ <- d %>% group_by(target, feature_name) %>%
  group_modify(function(g, k) {
    lo <- max(tapply(g$x, g$nrand, min)); hi <- min(tapply(g$x, g$nrand, max))
    xs <- seq(lo, hi, length.out = 100)
    g %>% group_by(nrand) %>%
      reframe(y = approx(x, partial_dep, xout = xs, ties = mean)$y, x = xs)
  }) %>% ungroup() %>%
  group_by(target, feature_name, x) %>%
  summarise(mean = mean(y), ymin = min(y), ymax = max(y), .groups = "drop")

change <- summ %>% group_by(target, feature_name) %>%
  summarise(x_low = first(x), pdp_low = first(mean), x_high = last(x), pdp_high = last(mean),
            .groups = "drop") %>%
  mutate(change_pct = 100 * (pdp_high - pdp_low) / pdp_low)
write.csv(change, file.path(in_dir, "pdp_absolute_change_summary_top5.csv"), row.names = FALSE)
print(change, n = Inf)

fs <- 8
ylims <- summ %>% group_by(target) %>% summarise(lo = min(ymin), hi = max(ymax), .groups = "drop")
panel <- function(tg, feat, first_col) {
  s <- summ %>% filter(target == tg, feature_name == feat)
  ggplot(s, aes(x, mean)) +
    geom_ribbon(aes(ymin = ymin, ymax = ymax), fill = cols[[tg]], alpha = 0.25) +
    geom_line(colour = cols[[tg]], linewidth = 0.7) +
    coord_cartesian(ylim = unlist(ylims[ylims$target == tg, c("lo", "hi")])) +
    labs(x = x_labels[[feat]], y = if (first_col) paste0(tg, " (mg L⁻¹)") else NULL) +
    theme_classic(base_size = fs) +
    scale_x_continuous(expand = expansion(mult = c(0.03, 0.08))) +
    theme(axis.title.x = element_text(size = fs - 1),
          plot.margin = margin(12, 6, 4, 4))
}

rows <- lapply(names(targets), function(t) {
  lapply(seq_along(top5[[t]]), function(j) panel(targets[[t]], top5[[t]][j], j == 1))
})
p <- plot_grid(plotlist = unlist(rows, recursive = FALSE), ncol = 5,
               labels = paste0(letters[1:15], "."),
               label_size = fs + 1, label_fontface = "bold", align = "hv")

out <- "../figures"
ggsave(file.path(out, "figureS_pdp_absolute_concentrations_top5.png"), p, width = 22, height = 14, units = "cm", dpi = 300, bg = "white")
ggsave(file.path(out, "figureS_pdp_absolute_concentrations_top5.pdf"), p, width = 22, height = 14, units = "cm", bg = "white", device = cairo_pdf)
