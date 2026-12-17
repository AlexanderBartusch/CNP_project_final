############################################################################
# r11_table2_absolute_vs_rfr_changes.R
# Revision 1, Science Advances aeh5021 (response to Reviewer 2: absolute vs.
#   relative concentrations)
#
# Description:
#   Table 2 of the revised manuscript: for the five catchment attributes of
#   Figure 4, the change of the predicted absolute concentrations of rOC, rN
#   and rP and of the predicted Redfield-normalized shares rOC_RFR, rN_RFR and
#   rP_RFR (%), from the 5th to the 95th percentile of the attribute.
#   Both parts come from partial dependence (mean of the five model fits,
#   train-test splits) on the same grid (5th to 95th percentile, 100 points):
#   absolute concentrations from p_30a, Redfield-normalized shares from p_30.
#
# INPUT:
#   ../output_data/ML_analysis/partial_dependence_plots_paper/pdp_results_original_scale_average.csv (p_30)
#   ../output_data/ML_analysis/partial_dependence_plots_abs_conc_supplement/pdp_absolute_change_summary.csv (r08)
# OUTPUT:
#   ../output_data/ML_analysis/table2_absolute_vs_rfr_changes.csv
#   ../output_data/ML_analysis/table2_absolute_vs_rfr_changes.md (Markdown table)
# Run (after r08): cd R && Rscript r11_table2_absolute_vs_rfr_changes.R
############################################################################

suppressPackageStartupMessages(library(tidyverse))

ml_dir <- "../output_data/ML_analysis"
features <- c(ppd_pk_uav = "Population density", hdi_ix_sav = "Human development index",
              wet_pc_ug2 = "Wetland extent", swc_pc_uyr = "Soil water content",
              pet_mm_uyr = "Potential evapotranspiration")
units <- c(ppd_pk_uav = "people km^-2^", hdi_ix_sav = "(-)", wet_pc_ug2 = "%",   # units as in Figure 4
           swc_pc_uyr = "%", pet_mm_uyr = "mm y^-1^")

# Redfield-normalized shares: mean partial dependence at both ends of the common grid
pdp <- read.csv(file.path(ml_dir, "partial_dependence_plots_paper/pdp_results_original_scale_average.csv")) %>%
  filter(feature_name %in% names(features))
ends <- pdp %>% group_by(feature_name, nrand) %>%
  summarise(lo = min(feature_val), hi = max(feature_val), .groups = "drop") %>%
  group_by(feature_name) %>% summarise(lo = max(lo), hi = min(hi), .groups = "drop")
rfr <- pdp %>% left_join(ends, by = "feature_name") %>%
  group_by(feature_name, var, nrand) %>%
  summarise(low = approx(feature_val, partial_dep, xout = first(lo), ties = mean)$y,
            high = approx(feature_val, partial_dep, xout = first(hi), ties = mean)$y, .groups = "drop") %>%
  group_by(feature_name, var) %>%
  summarise(low = 100 * mean(low), high = 100 * mean(high), .groups = "drop") %>%
  mutate(var = recode(var, c_imbal = "rOC", n_imbal = "rN", p_imbal = "rP"))

# absolute concentrations: change (%) written by r08 (same grid)
abs_chg <- read.csv(file.path(ml_dir, "partial_dependence_plots_abs_conc_supplement/pdp_absolute_change_summary.csv")) %>%
  select(feature_name, var = target, x_low, x_high, change_pct)

tab <- abs_chg %>% left_join(rfr, by = c("feature_name", "var")) %>%
  mutate(feature_name = factor(feature_name, levels = names(features)),
         var = factor(var, levels = c("rOC", "rN", "rP"))) %>%
  arrange(feature_name, var) %>%
  mutate(rfr_change_pct = 100 * (high - low) / low)   # relative change of the Redfield-normalized share
write.csv(tab, file.path(ml_dir, "table2_absolute_vs_rfr_changes.csv"), row.names = FALSE)

# Markdown table: one row per attribute
fmt_pct <- function(x) ifelse(abs(x) < 0.5, "±0", sprintf("%+.0f", x))
fmt_x   <- function(x) vapply(x, function(v) format(signif(v, 3), big.mark = ",", scientific = FALSE, trim = TRUE), "")
md <- tab %>%
  mutate(abs = fmt_pct(change_pct), share = fmt_pct(rfr_change_pct)) %>%
  select(feature_name, x_low, x_high, var, abs, share) %>%
  pivot_wider(names_from = var, values_from = c(abs, share)) %>%
  mutate(attribute = features[as.character(feature_name)],
         range = paste(fmt_x(x_low), "→", fmt_x(x_high), units[as.character(feature_name)]))   # x_low, x_high already in display units (r08)
lines <- c("| Catchment attribute | 5th → 95th percentile | rOC (%) | rN (%) | rP (%) | rOC~RFR~ (%) | rN~RFR~ (%) | rP~RFR~ (%) |",
           "|:------------------------|:---------------------|--------:|--------:|--------:|--------:|--------:|--------:|",   # dash counts set the column widths in the PDF
           sprintf("| %s | %s | %s | %s | %s | %s | %s | %s |", md$attribute, md$range,
                   md$abs_rOC, md$abs_rN, md$abs_rP, md$share_rOC, md$share_rN, md$share_rP))
writeLines(lines, file.path(ml_dir, "table2_absolute_vs_rfr_changes.md"))
cat(lines, sep = "\n")
