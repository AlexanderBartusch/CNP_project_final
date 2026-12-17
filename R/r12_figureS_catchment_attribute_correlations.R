############################################################################
# r12_figureS_catchment_attribute_correlations.R
# Revision 1, Science Advances aeh5021 (response to Reviewer 2, comment on
#   line 293: collinearity of catchment attributes)
#
# Description:
#   Supplementary Figure S5: Spearman rank correlations between the 33
#   catchment attributes used in the GBRT models (n = 3,496 catchments).
#   Lower triangle, coefficients printed in each cell.
#
# INPUT:
#   ../output_data/input_ML_learning/median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv
# OUTPUT:
#   ../output_data/ML_analysis/figureS5_catchment_attribute_correlations.png
#   ../output_data/ML_analysis/catchment_attribute_spearman_correlations.csv
# Run: cd R && Rscript r12_figureS_catchment_attribute_correlations.R
############################################################################

suppressPackageStartupMessages(library(tidyverse))

dat <- read.csv("../output_data/input_ML_learning/median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv")

# attribute names as in Figure 3 of the main text (p_29)
labels <- c(
  UP_AREA = "Upstream area", twi90 = "90th percentile TWI", slp_dg_uav = "Terrain slope",
  for_pc_use = "Forest extent", crp_pc_use = "Cropland extent", pst_pc_use = "Pasture extent",
  ppd_pk_uav = "Population density", run_mm_syr = "Runoff", inu_pc_umn = "Inundation extent",
  dor_pc_pva = "Degree of regulation", ria_ha_usu_perkm2 = "River area",
  riv_tc_usu_perkm2 = "River volume", ele_mt_uav = "Mean elevation", sgr_dk_sav = "Stream gradient",
  tmp_dc_uyr = "Mean air temperature", pre_mm_uyr = "Mean precipitation",
  pet_mm_uyr = "Potential evapotranspiration", aet_mm_uyr = "Actual evapotranspiration",
  snw_pc_uyr = "Snow cover", wet_pc_ug2 = "Wetland extent", ire_pc_use = "Irrigated land extent",
  gla_pc_use = "Glacier extent", prm_pc_use = "Permafrost extent",
  pac_pc_use = "Protected area extent", cly_pc_uav = "Clay content", slt_pc_uav = "Silt content",
  snd_pc_uav = "Sand content", soc_th_uav = "Soil organic carbon",
  swc_pc_uyr = "Soil water content", kar_pc_use = "Karst extent", ero_kh_uav = "Erosion",
  gdp_ud_usu = "Gross domestic product", hdi_ix_sav = "Human development index")

stopifnot(all(names(labels) %in% names(dat)))
rho <- cor(dat[, names(labels)], method = "spearman", use = "pairwise.complete.obs")
dimnames(rho) <- list(labels, labels)

out_dir <- "../output_data/ML_analysis"
write.csv(round(rho, 3), file.path(out_dir, "catchment_attribute_spearman_correlations.csv"))

# order attributes by hierarchical clustering on 1 - |rho|, so correlated groups lie together
ord <- hclust(as.dist(1 - abs(rho)), method = "average")$order
lev <- rownames(rho)[ord]
long <- as.data.frame(as.table(rho)) %>%
  setNames(c("a", "b", "rho")) %>%
  mutate(a = factor(a, levels = lev), b = factor(b, levels = lev)) %>%
  filter(as.integer(a) > as.integer(b))

p <- ggplot(long, aes(b, a, fill = rho)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  geom_text(aes(label = sub("^(-?)0\\.", "\\1.", sprintf("%.2f", rho))), size = 2.1) +
  scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b", limits = c(-1, 1),
                       name = expression("Spearman" ~ rho)) +
  scale_x_discrete(position = "bottom") +
  coord_fixed() +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 9) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5),
        panel.grid = element_blank(), legend.position = "inside", legend.position.inside = c(0.8, 0.3), legend.direction = "horizontal", legend.key.width = unit(1.2, "cm"))

ggsave(file.path(out_dir, "figureS5_catchment_attribute_correlations.png"), p,
       width = 22, height = 21, units = "cm", dpi = 300, bg = "white")
cat("Pairs with |rho| > 0.7:", sum(abs(long$rho) > 0.7), "\n")
