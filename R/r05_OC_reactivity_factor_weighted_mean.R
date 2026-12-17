############################################################################
# author Daniel Graeber, Alexander Bartusch
# last change: 16.12.2026 (revision 1, Science Advances aeh5021)
#
# Description:
#   Reproduces the organic carbon (OC) reactivity factor of 10.08 % used to estimate
#   reactive organic carbon (rOC = OC x reactivity factor) in all analyses of this project.
#   The factor is the mean biological reactivity of OC of four riverine categories,
#   weighted by their number of samples, from the global meta-analysis of
#   Stutter et al. (2018):
#     moorland rivers, forested rivers, urban runoff, agricultural rivers.
#
# INPUT:
#   ../input_data/stutter2018_OC_reactivity_by_category.csv
#   Columns:
#     category_stutter2018_SI    category as in the Supplementary Information table of
#                                Stutter et al. (2018), dark incubations
#     category_stutter2018_text  category name as in the main text of Stutter et al. (2018)
#     rOC_mean_percent           weighted mean biological reactivity of OC (% of OC)
#     rOC_se_percent             standard error of rOC_mean_percent (%)
#     n_spatial_samples          number of spatial samples per category
#     n_studies                  number of studies per category
#     used_for_reactivity_factor TRUE for the four categories used for the weighted mean
#   Source of all values: Supplementary Information table of
#     Stutter, M.I., Graeber, D., Evans, C.D., Wade, A.J., Withers, P.J.A. (2018) Balancing
#     macronutrient stoichiometry to alleviate eutrophication. Science of the Total
#     Environment 634, 439-447, https://doi.org/10.1016/j.scitotenv.2018.03.298
#     (rows "Weighted means +-1 s.e. (n, spatial samples (n, studies))", section (a) dark-only
#     incubations). Identical to Table A.3 in Bartusch, A. (2024), master thesis.
#
# OUTPUT:
#   printed weighted mean (expected: 10.08 %)
#
# RUN (from the repository root):
#   cd R && Rscript r05_OC_reactivity_factor_weighted_mean.R
############################################################################

reactivity <- read.csv("../input_data/stutter2018_OC_reactivity_by_category.csv")

used <- subset(reactivity, used_for_reactivity_factor)

# sample-weighted mean of the category means:
reactivity_factor <- sum(used$rOC_mean_percent * used$n_spatial_samples) / sum(used$n_spatial_samples)

print(used[, c("category_stutter2018_text", "rOC_mean_percent", "n_spatial_samples", "n_studies")], row.names = FALSE)
cat(sprintf("\nTotal spatial samples: %d\n", sum(used$n_spatial_samples)))
cat(sprintf("Sample-weighted OC reactivity factor: %.2f %%\n", reactivity_factor))

# the value used in the manuscript and in r04_ternary_plots_varying_OC_bioavailability.R:
stopifnot(round(reactivity_factor, 2) == 10.08)
