# r08_figureS_pdp_absolute_concentrations.R
#
# Supplementary figure (revision 1, Reviewer 2): partial dependence of the ABSOLUTE
# concentrations of rOC, rN (DIN) and rP (SRP) on the five catchment attributes shown in
# Figure 3 (population density, human development index, wetland extent, soil water
# content, potential evapotranspiration). Companion to Figure 3 (r07), which shows the
# Redfield-normalized concentrations.
#
# Input (written by python/STEP_D_ML_analysis/2_feature_analysis/p_30a_...ipynb):
#   ../output_data/ML_analysis/partial_dependence_plots_abs_conc_supplement/
#       pdp_results_original_scale_average.csv
#   columns: var, feature_name, nrand, feature_val, partial_dep  (original scale, mg/L)
# Output:
#   ../figures/figureS_pdp_absolute_concentrations.png / .pdf
#   ../output_data/ML_analysis/partial_dependence_plots_abs_conc_supplement/
#       pdp_absolute_change_summary.csv  (mean PDP at the 5th and 95th percentile of each attribute)
#
# Lines: mean over the five data splits; ribbons: range (min-max) over the five splits.
# The y-axis is common within each row (target) so that the attributes can be compared.
# Run from the R folder: Rscript r08_figureS_pdp_absolute_concentrations.R

suppressPackageStartupMessages({
  library(tidyverse)
  library(cowplot)
})

in_dir <- "../output_data/ML_analysis/partial_dependence_plots_abs_conc_supplement"
pdp <- read.csv(file.path(in_dir, "pdp_results_original_scale_average.csv"))

features <- c("ppd_pk_uav", "hdi_ix_sav", "wet_pc_ug2", "swc_pc_uyr", "pet_mm_uyr")
x_labels <- c(
  ppd_pk_uav = "Population density\n(people km⁻²)",
  hdi_ix_sav = "Human development\nindex (-)",
  wet_pc_ug2 = "Wetland extent\n(%)",
  swc_pc_uyr = "Soil water content\n(%)",
  pet_mm_uyr = "Potential evapo-\ntranspiration (mm y⁻¹)")
x_scale <- c(ppd_pk_uav = 1, hdi_ix_sav = 1 / 1000, wet_pc_ug2 = 1, swc_pc_uyr = 1, pet_mm_uyr = 1)  # HDI stored x 1000

targets <- c(median_DOC_TOC_bioav = "rOC", median_DIN = "rN", median_SRP = "rP")
cols    <- c(rOC = "#DAA520", rN = "#4169E1", rP = "#006400")   # as the ternary axes of Figure 3

d <- pdp %>%
  filter(var %in% names(targets), feature_name %in% features) %>%
  mutate(target = factor(targets[var], levels = targets),
         x = feature_val * x_scale[feature_name])

# the five splits share the grid only approximately (grid from each training set): interpolate
# each split onto a common grid per attribute before averaging
grid_df <- d %>% group_by(feature_name) %>%
  summarise(lo = max(tapply(x, nrand, min)), hi = min(tapply(x, nrand, max)), .groups = "drop")
summ <- d %>% group_by(target, feature_name, nrand) %>%
  group_modify(function(g, k) {
    gr <- grid_df %>% filter(feature_name == k$feature_name)
    xs <- seq(gr$lo, gr$hi, length.out = 100)
    tibble(x = xs, y = approx(g$x, g$partial_dep, xout = xs, ties = mean)$y)
  }) %>% ungroup() %>%
  group_by(target, feature_name, x) %>%
  summarise(mean = mean(y), ymin = min(y), ymax = max(y), .groups = "drop")

# summary table: mean PDP at the lower and upper end of each attribute (5th / 95th percentile grid)
change <- summ %>% group_by(target, feature_name) %>%
  summarise(x_low = first(x), pdp_low = first(mean), x_high = last(x), pdp_high = last(mean),
            .groups = "drop") %>%
  mutate(change_pct = 100 * (pdp_high - pdp_low) / pdp_low)
write.csv(change, file.path(in_dir, "pdp_absolute_change_summary.csv"), row.names = FALSE)
print(change, n = Inf)

fs <- 8
# common y-axis per row (target), so that the attributes can be compared within a row
ylims <- summ %>% group_by(target) %>% summarise(lo = min(ymin), hi = max(ymax), .groups = "drop")
panel <- function(tg, feat, first_col, last_row) {
  s <- summ %>% filter(target == tg, feature_name == feat)
  ggplot(s, aes(x, mean)) +
    geom_ribbon(aes(ymin = ymin, ymax = ymax), fill = cols[[tg]], alpha = 0.25) +
    geom_line(colour = cols[[tg]], linewidth = 0.7) +
    coord_cartesian(ylim = unlist(ylims[ylims$target == tg, c("lo", "hi")])) +
    labs(x = if (last_row) x_labels[[feat]] else NULL,
         y = if (first_col) paste0(tg, " (mg L⁻¹)") else NULL) +
    theme_classic(base_size = fs) +
    theme(axis.title.x = element_text(size = fs - 1))
}

rows <- lapply(seq_along(targets), function(i) {
  lapply(seq_along(features), function(j)
    panel(targets[[i]], features[[j]], j == 1, i == length(targets)))
})
p <- plot_grid(plotlist = unlist(rows, recursive = FALSE), ncol = length(features),
               labels = paste0(letters[seq_len(length(targets) * length(features))], "."),
               label_size = fs + 1, label_fontface = "bold", align = "hv")

out <- "../figures"
ggsave(file.path(out, "figureS_pdp_absolute_concentrations.png"), p, width = 22, height = 13, units = "cm", dpi = 300, bg = "white")
ggsave(file.path(out, "figureS_pdp_absolute_concentrations.pdf"), p, width = 22, height = 13, units = "cm", bg = "white", device = cairo_pdf)
