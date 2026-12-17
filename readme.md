
# Content:

This repository contains Python and R code scripts to reproduce the results of the manuscript titled "Human pressures reshape reactive carbon, nitrogen, and phosphorus imbalances in freshwaters across continents". 

# Required input data:

* 7 water quality datasets
* 7 files containing the corresponding station IDs with coordinates
* HYDROBASINS: layer: BasinATLAS_v10_lev12
* HYDRORIVERS: HydroRIVERS_v10
* TWI: TWI_global.tif file calculated in QGIS

The data required for this project are permanently archived on [Zenodo](https://doi.org/10.5281/zenodo.25328356). The Zenodo repository includes:

* raw data (unmodified), except the German water quality data (see below)
* data description and all information regarding the original data sources and download procedures
* the preprocessed dataset used in the analyses presented here

Unzip raw_quality.zip and raw_station.zip from Zenodo into input_data/ (giving input_data/raw_quality/ and input_data/raw_station/), and the geodata ZIP files into input_data/geodata/.

The raw water quality data for Germany cannot be published due to license restrictions of the data owners (German federal state authorities). The aggregated German data are included in the preprocessed dataset median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv.

# Quick start: reproduce all results

This is the easiest way to reproduce the results of the manuscript (Figures 1 to 4 of the revised manuscript, the sensitivity analysis and Supplementary Figures S3 to S5). It starts from the preprocessed dataset on Zenodo, so you do not need the raw data. No programming knowledge is needed: you install three free programs and then type four commands. Tested with Python 3.13 and R 4.5.3.

## Step 1: Install three programs (once)

You need Git (downloads the code), Python (runs the analyses) and R (draws the figures).

**Windows:** download and install the following, each time accepting the default options:

1. Git for Windows: https://git-scm.com/download/win
2. Python 3.13: https://www.python.org/downloads/ (choose a version starting with 3.13)
3. R 4.5.3: https://cran.r-project.org/bin/windows/base/old/4.5.3/

All commands below are typed into **Git Bash**, a command window that comes with Git. Find it in the Start menu.

**Linux:** open a terminal and type, depending on your system:

* Fedora: the R packages are available ready-built from the COPR repository iucar/cran, so nothing needs to be compiled:
  ```bash
  sudo dnf copr enable iucar/cran
  sudo dnf install git python3.13 R-core R-CRAN-tidyverse R-CRAN-ggtern R-CRAN-cowplot R-CRAN-gridExtra R-CRAN-maps R-CRAN-svglite
  ```
* Ubuntu/Debian: `sudo apt install git r-base python3.13 python3.13-venv` (if Python 3.13 is not found, first type `sudo add-apt-repository ppa:deadsnakes/ppa`)

**macOS:** install Python 3.13 from https://www.python.org/downloads/ and R 4.5.3 from https://cran.r-project.org/bin/macosx/. Git is installed by typing `xcode-select --install` in the Terminal (Applications → Utilities).

## Step 2: Download the code (once)

Open Git Bash (Windows) or a terminal (Linux, macOS) and type the following lines one by one, each followed by Enter:

```bash
cd ~
git clone https://github.com/AlexanderBartusch/CNP_project_final.git
cd CNP_project_final
```

`cd ~` goes to your personal folder. `git clone` downloads the code into a new folder CNP_project_final there. `cd CNP_project_final` goes into this folder. All following commands must be typed in this folder. If you open a new window later, first type `cd ~/CNP_project_final`.

The folder is then here (you can also use any other folder instead of your personal folder: change into it with `cd` before `git clone`, and the subfolder CNP_project_final is created there):

* Windows: C:\Users\<your name>\CNP_project_final (in the File Explorer)
* Linux: /home/<your name>/CNP_project_final
* macOS: /Users/<your name>/CNP_project_final

Note for Windows: in Git Bash, folders are always separated by a forward slash `/`, as on Linux and macOS, and not by a backslash `\` as in the File Explorer. Therefore all commands in this guide are the same on all three systems.

## Step 3: Install the Python and R packages (once)

```bash
bash setup.sh
```

This installs the additional Python packages in the versions we used, and any missing R packages. It takes about 5–20 minutes. At the end, it lists the installed R package versions next to the versions we tested; small differences usually do not matter. On Linux other than Fedora, missing R packages are compiled, which can take 30 minutes or more. Your other Python and R installations are not changed: the Python packages are installed into a separate folder (.venv) inside CNP_project_final.

## Step 4: Run the analyses

```bash
bash run_from_preprocessed.sh
```

This downloads the preprocessed dataset from Zenodo and runs all analyses (about 1–2 hours). The figures are then in the folder CNP_project_final/figures, the results tables in CNP_project_final/output_data.

**If something goes wrong:** the message on the screen names the step that failed and a log file with details. If Python or R is not found although it is installed, give its location, for example `PYTHON="/c/Users/<your name>/AppData/Local/Programs/Python/Python313/python.exe" bash setup.sh` or `RSCRIPT="/c/Program Files/R/R-4.5.3/bin/Rscript.exe" bash setup.sh`.

*Details for experienced users:* run_from_preprocessed.sh runs p_19, p_27 to p_33 and the R scripts r04 to r12. The hyperparameter searches p_20 to p_26 are not repeated; their results are in input_data/. p_18 (correlation matrix; needs intermediate files of steps B and C) and p_32 (feature interactions; needs additional packages) are not included. Executed copies of the notebooks are written to output_data/executed_notebooks/.


# Full workflow from the raw data

Steps A to C additionally need the packages listed as "only for steps A to C" in requirements.txt (Python) and exactextractr, terra and sf (R; set install_step_C <- TRUE in install_R_packages.R). The German raw data are not included (see above).

**To reproduce the results from the raw data run the given Python and R scripts in the given order:**

# Data preparation:

## A.) python/STEP_A_outlier_remove_raw_data:

Steps A to C start from the raw data. Because the German raw data are not publicly available, these steps can be run with the six other water quality datasets only and do not reproduce the German part of the preprocessed dataset. To reproduce all results (step D and the R scripts), use the preprocessed dataset from Zenodo, which includes the aggregated German data.

1. p_01_detection_and_removal_outlier_raw_data.ipynb
2. p_02_data_analysis_after_outlier_removal.ipynb

## B.) python/STEP_B_merge_datasets:

3. p_03_mergeStationData.ipynb
4. p_04_merge_outlier_removed_RawData.ipynb
5. p_05_filter_dup_rows_merged_RawData.ipynb
6. p_06_assign_stations_to_HydroRivers.ipynb
7. p_07_Assign_stations_subbasins.ipynb
8. p_08_compute_distance_matrix.ipynb
9. p_09_compute_subset_distance_matrix.ipynb
10. p_10_filter_pot_duplicated_stations_add_infos.ipynb
11. p_11_agg_0km_dist_stations_and_wq_data.ipynb

## C.) python/STEP_C_aggregate_data_by_catchments:

12. p_12_generate_table_wq_data_subbasin.ipynb
13. p_13_filter_wq_data_HYBAS_CNP_available.ipynb (also writes the catchment centroids for the map in Figure 2 to output_data/catchment_centroids.csv)
14. p_14_extract_basin_attributes_basins_data_ava.ipynb
15. R/r_01_extract_TWI90_of_each_catchment_DOC_DIN_SRP.R (90th percentile of the topographic wetness index (TWI90) per catchment with exactextractr; reads input_data/geodata/TWI_global.tif and output_data/CNP_data_catchments/DOC_TOC_DIN_SRP_daily_median_sd_subbasins.shp from p_13; writes output_data/TWI_QGIS_and_TWI90_extraction/TWI90_DOC_TOC_DIN_SRP_subbasins.csv, which is read by p_17 and p_18; run with `cd R && Rscript r_01_extract_TWI90_of_each_catchment_DOC_DIN_SRP.R`)
    - p_15_extract_TWI90_of_all_available_catchments_globTWI.ipynb (optional cross-check of TWI90 in Python with rasterstats; its output TWI90_DOC_TOC_DIN_SRP_subbasins_python.csv is not used in the further analysis)
16. p_16_select_relevant_columns_cnp_export.ipynb
17. p_17_datapreperation_MLmodels_input.ipynb
18. p_18_matrix_correlation_features.ipynb
19. p_19_base_statistics_nutrient_data.ipynb


# Machine learning models and analysis of the results:

## D.) python/STEP_D_ML_analysis:

### 1_hyperparameter_tuning:

20. p_20_DIN_boxcox_redfield_randomizedsearch.ipynb
21. p_21_DINabs_boxcox_redfield_randomizedsearch.ipynb
22. p_22_rOC_boxcox_redfield_randomizedsearch.ipynb
23. p_23_rOCabs_boxcox_redfield_randomizedsearch.ipynb
24. p_24_SRP_boxcox_redfield_randomizedsearch.ipynb
25. p_25_SRPabs_boxcox_redfield_randomizedsearch.ipynb
26. p_26_rerun_optimized_models.ipynb

The optimized hyperparameters selected from the randomized searches (p_20–p_25) are provided in input_data/optimized_model_parms_for_importance_calculation.csv and are read by p_26, p_27, p_30, p_32 and p_33. All notebooks of STEP_D read the model input median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv from output_data/input_ML_learning/, where p_17 writes it; alternatively, place the preprocessed dataset from Zenodo there.


### 2_feature_analysis:

27. p_27_feature_importance_analysis.ipynb
28. p_28_relative_perm_importance_rescaled_100percent.ipynb
29. p_29_relative_perm_importance_barplots_paper.ipynb
30. p_30_final_calculation_partial_dependence_values_orig_scale_paper.ipynb
    - p_30a_partial_dependence_values_absolute_concentrations_supplement.ipynb (revision 1: partial dependence of the absolute concentrations of rOC, rN and rP on the five attributes of Figure 4; same data splits and settings as p_30; writes output_data/ML_analysis/partial_dependence_plots_abs_conc_supplement/)
    - p_30b_partial_dependence_values_absolute_concentrations_top5_supplement.ipynb (revision 1: as p_30a, but for the five most important attributes of each absolute-concentration model, read from the p_28 ranking files in output_data/ML_analysis/feature_importances/; writes output_data/ML_analysis/partial_dependence_plots_abs_conc_top5_supplement/)
31. p_31_orig_scale_partial_dependence_plots.ipynb
32. p_32_feature_interaction_calculation.ipynb
33. p_33_model_predictions_optimized_models.ipynb


# To reproduce Figures 2 and 4 of the revised manuscript and the sensitivity analysis run the following R scripts:

34. r06_figure1_ternary_map_barplots.R (Figure 2 of the revised manuscript, Figure 1 of the original submission: ternary plot, map and bar plots of the depletion classes at the weighted-mean OC reactivity factor of 10.08 %, with lower and upper bounds of 4 % and 18.5 %; reads median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv from output_data/input_ML_learning/ and output_data/catchment_centroids.csv from p_13; run with `cd R && Rscript r06_figure1_ternary_map_barplots.R`; replaces r_02_ternary_plots_SRP_results_paper_redfield.R of the original submission)
35. r07_figure3_pdp_ternary.R (Figure 4 of the revised manuscript, Figure 3 of the original submission: partial dependence and ternary plots of the five most important catchment attributes; reads the outputs of p_30 and p_33 and median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv from output_data/input_ML_learning/; run with `cd R && Rscript r07_figure3_pdp_ternary.R`; replaces r_03_ternary_plots_most_important_features.R and the manual assembly of the figure in the original submission)
36. r04_ternary_plots_varying_OC_bioavailability.R (sensitivity analysis of the OC reactivity factor: 2, 4, 6.9, 10.08, 18.5 and 44.8 %; reads median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv from output_data/input_ML_learning/, written by p_17 or downloaded from Zenodo; run with `cd R && Rscript r04_ternary_plots_varying_OC_bioavailability.R`)

# To reproduce the OC reactivity factor of 10.08 % run:

37. r05_OC_reactivity_factor_weighted_mean.R (sample-weighted mean OC reactivity of moorland rivers, forested rivers, urban runoff and agricultural rivers from Stutter et al. 2018; data in input_data/stutter2018_OC_reactivity_by_category.csv; run with `cd R && Rscript r05_OC_reactivity_factor_weighted_mean.R`)

# To reproduce Supplementary Figures S4 and S5 and Figure 5 of the revised manuscript (revision 1) run:

38. r08_figureS_pdp_absolute_concentrations.R (Figure S4: partial dependence of the absolute concentrations of rOC, rN and rP on the five attributes of Figure 4; reads the output of p_30a; writes figures/figureS_pdp_absolute_concentrations.png/.pdf and a summary of the changes along each attribute, pdp_absolute_change_summary.csv; run with `cd R && Rscript r08_figureS_pdp_absolute_concentrations.R`)
39. r09_figureS_pdp_absolute_concentrations_top5.R (Figure S5: as r08, for the five most important attributes of each absolute-concentration model; reads the output of p_30b and the p_28 ranking files; writes figures/figureS_pdp_absolute_concentrations_top5.png/.pdf and pdp_absolute_change_summary_top5.csv; run with `cd R && Rscript r09_figureS_pdp_absolute_concentrations_top5.R`)
40. r11_figure5_absolute_vs_rfr_changes.R (Figure 5 of the revised manuscript: predicted changes in the absolute and Redfield-normalized concentrations of rOC, rN and rP from the 5th to the 95th percentile of the five attributes of Figure 4, as bar plots with the range of the five model fits; reads the outputs of p_30, p_30a and r08, so run it after r08; writes figures/figure5_absolute_vs_rfr_changes.png/.pdf and output_data/ML_analysis/figure5_absolute_vs_rfr_changes.csv; run with `cd R && Rscript r11_figure5_absolute_vs_rfr_changes.R`)

# To reproduce Supplementary Figure S3 of the revised manuscript (correlations between the catchment attributes) run:

41. r12_figureS_catchment_attribute_correlations.R (Spearman rank correlations between the 33 catchment attributes used in the machine learning models; reads output_data/input_ML_learning/median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv; writes figures/figureS_catchment_attribute_correlations.png and output_data/ML_analysis/catchment_attribute_spearman_correlations.csv; run with `cd R && Rscript r12_figureS_catchment_attribute_correlations.R`)

# To reproduce the conceptual Figure 1 of the revised manuscript, or to try your own scenarios, run:

42. r10_figure1_concept_scenarios.R (hypothesized effects of catchment drivers on the concentrations of rOC, rN and rP and on their Redfield-normalized shares; needs no data; the scenarios are defined in a small table at the top of the script, where you can change the concentrations or add your own scenarios; writes figures/figure1_concept_scenarios.png/.pdf; run with `cd R && Rscript r10_figure1_concept_scenarios.R`)



# Python version and modules

Python version 3.9.12 was used in the data analyses.

Revision 1 (December 2026): the notebooks p_27 to p_31 (including p_30a and p_30b) and p_33 were rerun and tested on Linux with Python 3.13.13, scikit-learn 1.6.1, pandas 2.2.3, numpy 2.2.3, scipy 1.18.1, matplotlib 3.9.4 and lightgbm 4.7.0. Newer versions of scikit-learn (1.7 or later), pandas (3.0 or later) and matplotlib (3.10 or later) are not compatible with these notebooks. The R scripts r04 to r12 were tested with R 4.5.3, ggplot2 4.0.3, ggtern 4.0.0, cowplot 1.2.0, tidyverse 2.0.0, maps 3.4.4, svglite 2.2.2.

The Python code within this repository only uses the following Python modules:

1. pandas
2. numpy
3. matplotlib.pyplot
4. glob
5. plotnine
6. os
7. geopandas as gpd
8. geodatasets
9. shapely
10. from shapely.geometry import Point
11. glob
12. tqdm
13. time
14. pickle
15. multiprocessing
16. seaborn
17. scipy
18. openpyxl
19. scikit-learn
20. lightgbm
21. shap
22. ast
23. pyartemis



# R version and packages

R version 4.4.2 was used in the data analyses.

The R code within this repository only uses the following R libraries:

1. exactextractr
2. terra
3. sf
4. tidyverse
5. ggplot2
6. ggpubr
7. ggtern
8. dplyr
9. lubridate
10. readxl
11. rnaturalearth
12. patchwork
13. latex2exp
14. grid
15. purrr
16. maps
17. cowplot


# Disclaimers

The authors do not take any responsibility for damage done to the user system by executing the code of this repository.
