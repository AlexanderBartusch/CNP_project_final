############################################################################
# author Alexander Bartusch
# last change: 16.12.2026 (revision 1, Science Advances aeh5021: rOC sensitivity)
#
# Description:
#   This script generates a series of ternary plots assuming different fractions of
#   bioavailable (reactive) organic carbon (rOC) in total dissolved/total organic carbon
#   (OC reactivity factor), classifies every catchment into depletion zones (same logic
#   as r_02_ternary_plots_SRP_results_paper_redfield.R) and reports the percentage of
#   catchments per depletion zone for every reactivity factor.
#
#   Abbreviations:
#     rOC = reactive organic carbon, rN = reactive nitrogen (here DIN),
#     rP  = reactive phosphorus (here SRP), DIN = dissolved inorganic nitrogen,
#     SRP = soluble reactive phosphorus, RFR = Redfield ratio (C:N:P = 106:16:1, molar).
#
#   OC reactivity factors (edit ONE line: `reactivity_factors` below):
#     2 %     boreal streams, short-term bioassays (Rulli et al. 2022; Berggren et al. 2025)
#     4 %     moorland rivers (Stutter et al. 2018)
#     6.9 %   forested headwater stream, flume experiment (Pasqualini et al. 2024)
#     10.08 % weighted average calculated from data compiled by Stutter et al. 2018
#             (factor used in the main text)
#     18.5 %  agricultural rivers (Stutter et al. 2018)
#     44.8 %  sewage effluents (Stutter et al. 2018)
#
# INPUT:
#   ../output_data/input_ML_learning/median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv
#   Written by p_17; also public on Zenodo (download and place it in
#   output_data/input_ML_learning/): https://doi.org/10.5281/zenodo.25328356
#   Columns used: HYBAS_ID, median_DOC_TOC_bioav (rOC at 10.08 % reactivity, mg/L),
#   median_DIN (mg/L), median_SRP (mg/L); one row per catchment (n = 3,496).
#
# OUTPUT (all relative to R/):
#   ../output_data/percentage_depletion_zones_sensitivity_reactivity_factor.csv
#   ../output_data/counts_depletion_zones_sensitivity_reactivity_factor.csv
#   ../figures/ternary_plots_CNP_basins/percentage_depletion_zones_sensitivity_reactivity_factor.{png,svg}
#   ../figures/ternary_plots_CNP_basins/tern_rfr_norm_OC-DIN_SRP_varying_rOC_median_confidence_lines.{png,svg}
#
# RUN (from the repository root):
#   cd R && Rscript r04_ternary_plots_varying_OC_bioavailability.R
#
############################################################################



# load required packages:
# (sf, rnaturalearth, readxl, lubridate, ggpubr removed: not used in this script)
library(tidyverse)
library(ggtern)
library(dplyr)
library(grid)
library(gridExtra)

# with Rscript, draw to a null device so that ggplotGrob() does not create R/Rplots.pdf:
if (!interactive()) pdf(NULL)


# working directory: the script is run from R/ (see RUN above); rstudioapi::setwd removed
# so that it also runs non-interactively with Rscript.


# create an output directory in figures subfolder if not already exists:
out_folder <- "../figures/ternary_plots_CNP_basins"
if (!dir.exists(out_folder)) dir.create(out_folder, recursive = TRUE)


# OC reactivity factors (percent of OC that is reactive) ----
# Add or remove a factor by editing this vector only; names are used as plot/table labels.
# Panels are tagged a, b, c, ... in the order given here.
reactivity_factors <- c(
  "2% boreal streams"              = 2,      # short-term bioassays (Rulli et al. 2022; Berggren et al. 2025)
  "4% moorland rivers"             = 4,      # Stutter et al. 2018
  "6.9% forested headwater stream" = 6.9,    # flume experiment (Pasqualini et al. 2024)
  "10.1% (used in main text)"     = 10.08,  # calculated from data compiled by Stutter et al. 2018 (main text)
  "18.5% agricultural rivers"      = 18.5,   # Stutter et al. 2018
  "44.8% sewage effluents"         = 44.8    # Stutter et al. 2018
  # , "100% fully reactive"   = 100   # optional: 100 % case (as in the previous version)
)

# reactivity factor used for median_DOC_TOC_bioav in the Zenodo file:
reactivity_factor_input <- 10.08


# Calculate mol ----
c_gmol <- 12.01
n_gmol <- 14.01
p_gmol <- 30.97



# Redfield ratio
c_imbal_eq_rfr <- function(cmol,nmol,pmol) (cmol / 106) / ((cmol / 106) + (nmol / 16) + (pmol))
n_imbal_eq_rfr <- function(cmol,nmol,pmol) (nmol / 16) / ((cmol / 106) + (nmol / 16) + (pmol))
p_imbal_eq_rfr <- function(cmol,nmol,pmol) pmol / ((cmol / 106) + (nmol / 16) + (pmol))



##### Read in input data (public Zenodo file, see header):-----
median_HYBAS_SRP <- read.csv("../output_data/input_ML_learning/median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv")

stopifnot(!anyDuplicated(median_HYBAS_SRP$HYBAS_ID),
          !anyNA(median_HYBAS_SRP[, c("median_DOC_TOC_bioav", "median_DIN", "median_SRP")]))



# Rescale rOC and normalize to the Redfield ratio for one reactivity factor ----
# The Zenodo file holds per-catchment medians of rOC at 10.08 %. Because the median is
# scale-equivariant (median(a * x) = a * median(x), a > 0), rOC for factor f is exactly
# median_DOC_TOC_bioav / 10.08 * f (same result as rescaling the daily data first).
rfr_normalize <- function(data, factor_percent) {
  data %>%
    mutate(median_DOC_TOC = median_DOC_TOC_bioav / reactivity_factor_input * factor_percent) %>%
    mutate(docb_mol = median_DOC_TOC / c_gmol) %>%
    mutate(nreact_mol = median_DIN / n_gmol) %>%
    mutate(srp_mol = median_SRP / p_gmol) %>%
    mutate(c_imbal = c_imbal_eq_rfr(cmol = docb_mol, nmol = nreact_mol, pmol = srp_mol)) %>%
    mutate(n_imbal = n_imbal_eq_rfr(cmol = docb_mol, nmol = nreact_mol, pmol = srp_mol)) %>%
    mutate(p_imbal = p_imbal_eq_rfr(cmol = docb_mol, nmol = nreact_mol, pmol = srp_mol))
}


# Depletion zones: identical logic to median_data_rfr_2 in r_02_ternary_plots_SRP_results_paper_redfield.R ----
classify_depletion <- function(data) {
  data %>%
    mutate(depletion = ifelse(p_imbal<=0.2 & c_imbal>=0.6 & n_imbal<=0.20, "rP & rN",
                              ifelse(p_imbal<=0.2 & c_imbal <= 0.8 & c_imbal >= 0.2 & n_imbal >=0.2, "rP",
                                     ifelse(p_imbal<=0.2 & c_imbal <= 0.2 & n_imbal >=0.6,"rP & rOC",
                                            ifelse(p_imbal<0.8 & c_imbal<=0.2 & n_imbal <=0.8 & n_imbal >=0.2,"rOC",
                                                   ifelse(p_imbal>=0.6 & c_imbal <= 0.2 & n_imbal <=0.2, "rOC & rN",
                                                          ifelse(p_imbal>=0.2 & p_imbal<=0.8 & c_imbal >= 0.2 & n_imbal <=0.2, "rN",
                                                                 ifelse(p_imbal<=0.6 & p_imbal >=0.2 & c_imbal <=0.6 & c_imbal>=0.2 & n_imbal <=0.6 & n_imbal >=0.2, "none",NA))))))))
}


# colours of depletion zones as in r_02 (my_colors2):
my_colors2 <- c("rP & rN" = "#e6ab02", "rP" = "#66a61e", "rP & rOC" = "#7570b3","rOC" = "#d95f02", "rOC & rN" = "#1b9e77", "rN" = "#a6761d", "none" = "#e7298a")
depletion_levels <- c("none", "rN", "rOC", "rOC & rN", "rP", "rP & rN", "rP & rOC")



# Rescale + classify for all reactivity factors (replaces the copy-pasted per-factor blocks) ----
median_data_rfr_all <- imap_dfr(reactivity_factors, function(f, lab) {
  median_HYBAS_SRP %>%
    rfr_normalize(f) %>%
    classify_depletion() %>%
    mutate(reactivity_factor = f, factor_label = lab)
}) %>%
  mutate(factor_label = factor(factor_label, levels = names(reactivity_factors)))

if (anyNA(median_data_rfr_all$depletion)) warning("Some catchments fall into no depletion zone (NA).")



# Tables: percentage of catchments per depletion zone and reactivity factor ----
# (same as table_percentage_depletion_zones in r_02, for every factor)
table_counts_depletion_zones <- median_data_rfr_all %>%
  group_by(factor_label, reactivity_factor, depletion) %>%
  summarize(occurrences = n(), .groups = "drop") %>%
  complete(nesting(factor_label, reactivity_factor), depletion = depletion_levels,
           fill = list(occurrences = 0L)) %>%
  group_by(factor_label) %>%
  mutate(n_catchments = sum(occurrences), percent = occurrences / n_catchments * 100) %>%
  ungroup() %>%
  mutate(depletion = factor(depletion, levels = depletion_levels)) %>%
  arrange(factor_label, depletion)

write.csv(table_counts_depletion_zones,
          "../output_data/counts_depletion_zones_sensitivity_reactivity_factor.csv",
          row.names = FALSE)

# wide table (rows = depletion zones, columns = reactivity factors) plus derived rows:
#   rN excess     = rOC + rP & rOC  (zones where rN is in excess relative to rOC)
#   any depletion = 100 - none
table_percentage_depletion_zones <- table_counts_depletion_zones %>%
  select(depletion, factor_label, percent) %>%
  mutate(depletion = as.character(depletion)) %>%
  pivot_wider(names_from = factor_label, values_from = percent)

derived_rows <- bind_rows(
  table_percentage_depletion_zones %>%
    filter(depletion %in% c("rOC", "rP & rOC")) %>%
    summarize(across(-depletion, sum)) %>% mutate(depletion = "rN excess (rOC + rP & rOC)"),
  table_percentage_depletion_zones %>%
    filter(depletion == "none") %>%
    mutate(across(-depletion, ~ 100 - .x)) %>% mutate(depletion = "any depletion (100 - none)")
)

n_catchments_row <- table_counts_depletion_zones %>%
  distinct(factor_label, n_catchments) %>%
  pivot_wider(names_from = factor_label, values_from = n_catchments) %>%
  mutate(depletion = "n catchments")

table_percentage_depletion_zones <- bind_rows(table_percentage_depletion_zones, derived_rows, n_catchments_row) %>%
  mutate(across(-depletion, ~ round(.x, 4)))

table_percentage_depletion_zones %>% mutate(across(-depletion, ~ round(.x, 2))) %>% print(width = Inf)

write.csv(table_percentage_depletion_zones,
          "../output_data/percentage_depletion_zones_sensitivity_reactivity_factor.csv",
          row.names = FALSE)



# Percentage bar plot across reactivity factors ----
# Fixed class order in all panels (ascending at 10.08 %, as in r_02) so the panels can be
# compared directly; bars labelled with their percentage.
order_ref <- table_counts_depletion_zones %>%
  filter(reactivity_factor == reactivity_factor_input) %>%
  arrange(occurrences) %>% pull(depletion) %>% as.character()
if (length(order_ref) == 0) order_ref <- depletion_levels

bar_data <- table_counts_depletion_zones %>%
  mutate(depletion = factor(depletion, levels = order_ref),
         panel = factor(paste0(letters[as.integer(factor_label)], "   rOC = ", factor_label),
                        levels = paste0(letters[seq_along(reactivity_factors)], "   rOC = ", names(reactivity_factors))))

percentage_depletion <- ggplot(bar_data, aes(x = depletion, y = percent / 100)) +
  geom_col(aes(fill = depletion), colour = "black", linewidth = 0.3, width = 0.8) +
  geom_text(aes(label = sprintf("%.2f", percent)), vjust = -0.4, size = 3) +
  facet_wrap(~ panel, ncol = min(3, length(reactivity_factors))) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1), expand = expansion(mult = c(0, 0.02))) +
  scale_fill_manual(values = my_colors2) +
  ylab("Percent of catchments") +
  xlab(NULL) +
  ggplot2::theme_classic(base_size = 14) +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1, colour = "black"),
        axis.text.y = element_text(colour = "black"),
        strip.background = element_blank(),
        strip.text = element_text(face = "bold", hjust = 0, size = 12),
        panel.spacing = unit(1, "lines"))
if (interactive()) print(percentage_depletion)  # show plot in RStudio only (no Rplots.pdf with Rscript)

for (ext in c("png", "svg")) {
  ggplot2::ggsave(percentage_depletion,
                  filename = paste0("percentage_depletion_zones_sensitivity_reactivity_factor.", ext),
                  path = out_folder,
                  width = 5 * min(3, length(reactivity_factors)),
                  height = 5 * ceiling(length(reactivity_factors) / 3), dpi = 300, bg = "white")
}



#  Ternary plot for one reactivity factor (plot style unchanged from the previous version) ----
ternary_plot <- function(data, tag, title) {
  data %>% ggtern(aes(x = p_imbal, y = c_imbal, z = n_imbal)) +
    geom_point(color = "steelblue",alpha = 0.4, size = 2, position = position_jitter_tern(x = 0.04, y = 0.04, z = 0.04)) +
    # RFR point (1:1:1) as a one-row layer (avoids drawing it once per catchment)
    geom_point(data = data.frame(x = 0.33, y = 0.33, z = 0.33), aes(x = x, y = y, z = z), size = 3, color = "black", pch = 16) +
    geom_confidence_tern(breaks = c(0.5, 0.9,0.95), color = "black", linewidth = 0.5)+  # ggplot2 >= 3.4: line width via linewidth (size = 4.5 is now drawn as a 4.5 mm line)
    Tlab("") + Llab("") + Rlab("") +
    Tarrowlab("rOC (%, RFR-normalized)") + Larrowlab("SRP (%, RFR-normalized)") + Rarrowlab("DIN (%, RFR-normalized)") +
    theme_light(base_size = 14) +
    theme_showarrows() +
    theme_latex(TRUE)+
    geom_path(data = data.frame(x = c(0.2, 0.2),
                                y = c(0.8, 0.0),
                                z = c(0.0, 0.8)),
              aes(x, y, z), color = "black", linetype = "dashed")+
    geom_path(data = data.frame(x = c(0.0, 0.8),
                                y = c(0.8, 0.0),
                                z = c(0.2, 0.2)),
              aes(x, y, z), color = "black", linetype = "dashed")+
    geom_path(data = data.frame(x = c(0.8, 0.0),
                                y = c(0.2, 0.2),
                                z = c(0.0, 0.8)),
              aes(x, y, z), color = "black", linetype = "dashed")+
    labs(tag = tag, title = title)+
    theme(plot.tag.position = c(0.03, 0.985), plot.tag = element_text(face = "bold", size = 16, hjust = 0, vjust = 1),
          plot.title = element_text(size = 13, hjust = 0.5))
}

# jitter is only used for display (classification uses the un-jittered values); fixed seed
# so that the figure is reproducible:
set.seed(42)
tern_plots <- imap(levels(median_data_rfr_all$factor_label), function(lab, i) {
  ternary_plot(median_data_rfr_all %>% filter(factor_label == lab),
               tag = letters[i], title = paste0("rOC = ", lab))
})


# COMBINE THE PLOTS (3 panels per row):
n_col <- min(3, length(tern_plots))
n_row <- ceiling(length(tern_plots) / n_col)
plot_combined <- arrangeGrob(grobs = lapply(tern_plots, ggplotGrob), ncol = n_col)

for (ext in c("png", "svg")) {
  ggplot2::ggsave(plot_combined,
                  filename = paste0("tern_rfr_norm_OC-DIN_SRP_varying_rOC_median_confidence_lines.", ext),
                  path = out_folder,
                  width = 4 * n_col, height = 4 * n_row, dpi = 300, bg = "white")
}
