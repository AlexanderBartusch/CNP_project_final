#!/usr/bin/env bash
# run_from_preprocessed.sh -- reproduce all results from the preprocessed dataset on Zenodo.
#
# The two input files are downloaded from the latest Zenodo version if they are not there yet:
#   median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv -> output_data/input_ML_learning/
#   catchment_centroids.csv                               -> output_data/
# The script only runs the analyses; it does not install anything. Set up first with: bash setup.sh
# If .venv exists (created by setup.sh), it is activated here; the notebooks run in its kernel "python3".
# Linux/macOS: run in a terminal. Windows: run in Git Bash (installed with Git for Windows).
# Run from the repository root: bash run_from_preprocessed.sh
# Executed copies of the notebooks are written to output_data/executed_notebooks/.
# Runtime: about 1-2 hours on a desktop computer (most of it in p_27 and p_30).
set -euo pipefail
ROOT="$(cd "$(dirname "$0")" && pwd)"
if   [ -f "$ROOT/.venv/bin/activate" ];     then source "$ROOT/.venv/bin/activate"       # Linux/macOS
elif [ -f "$ROOT/.venv/Scripts/activate" ]; then source "$ROOT/.venv/Scripts/activate"   # Windows
fi
source "$ROOT/find_rscript.sh"
OUT="$ROOT/output_data/executed_notebooks"; TMP="$OUT/tmp"
mkdir -p "$OUT" "$TMP"
export MPLBACKEND=Agg

# download the two input files from the latest Zenodo version, if they are not there yet
python - "$ROOT" <<'PY'
import json, os, sys, urllib.request
root = sys.argv[1]
targets = {"median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv": "output_data/input_ML_learning",
           "catchment_centroids.csv": "output_data"}
missing = {k: v for k, v in targets.items() if not os.path.exists(os.path.join(root, v, k))}
if missing:
    rec = json.load(urllib.request.urlopen("https://zenodo.org/api/records/17978253/versions/latest"))
    links = {f["key"]: f["links"]["self"] for f in rec["files"]}
    for name, folder in missing.items():
        os.makedirs(os.path.join(root, folder), exist_ok=True)
        print("downloading", name, "from Zenodo")
        urllib.request.urlretrieve(links[name], os.path.join(root, folder, name))
PY

run() {  # $1 notebook, $2 working directory, $3 name of the executed copy
  echo "$(date +%T) $3"
  papermill -k python3 --cwd "$2" "$1" "$OUT/$3" > "$OUT/$3.log" 2>&1 || { echo "FAILED: $3, see $OUT/$3.log"; exit 1; }
}
pertarget() {  # $1 notebook basename in $D, $2 target variable
  sed "s/target_var = 'median_DOC_TOC_bioav'/target_var = '$2'/" "$D/$1.ipynb" > "$TMP/${1}_$2.ipynb"
  run "$TMP/${1}_$2.ipynb" "$D" "${1}_$2.ipynb"
}

# output folders (not part of the repository; created here because not all notebooks create them)
for d in output_data/CNP_data_catchments output_data/ML_analysis/feature_importances \
         output_data/ML_analysis/partial_dependence_plots_paper output_data/ML_analysis/predicted_data \
         output_data/ML_analysis/partial_dependence_plots_abs_conc_supplement \
         output_data/ML_analysis/partial_dependence_plots_abs_conc_top5_supplement \
         figures/pdp_plots figures/ternary_plots_CNP_basins; do
  mkdir -p "$ROOT/$d"
done

# step C: base statistics
C="$ROOT/python/STEP_C_aggregate_data_by_catchments"
run "$C/p_19_base_statistics_nutrient_data.ipynb" "$C" p_19.ipynb

# step D: feature importance and partial dependence (hyperparameters from input_data/)
D="$ROOT/python/STEP_D_ML_analysis/2_feature_analysis"
for t in median_DOC_TOC_bioav median_DIN median_SRP c_imbal n_imbal p_imbal; do
  pertarget p_27_feature_importance_analysis "$t"
done
for t in median_DOC_TOC_bioav median_DIN median_SRP c_imbal n_imbal p_imbal; do
  pertarget p_28_relative_perm_importance_rescaled_100percent "$t"
done
run "$D/p_29_relative_perm_importance_barplots_paper.ipynb" "$D" p_29.ipynb
run "$D/p_30_final_calculation_partial_dependence_values_orig_scale_paper.ipynb" "$D" p_30.ipynb
run "$D/p_30a_partial_dependence_values_absolute_concentrations_supplement.ipynb" "$D" p_30a.ipynb
run "$D/p_30b_partial_dependence_values_absolute_concentrations_top5_supplement.ipynb" "$D" p_30b.ipynb
run "$D/p_31_orig_scale_partial_dependence_plots.ipynb" "$D" p_31.ipynb
run "$D/p_33_model_predictions_optimized_models.ipynb" "$D" p_33.ipynb

# R: OC reactivity factor, sensitivity analysis, Figures 1 and 3, Figure 5, Supplementary Figures S3 to S5
cd "$ROOT/R"
for r in r05_OC_reactivity_factor_weighted_mean r04_ternary_plots_varying_OC_bioavailability \
         r06_figure1_ternary_map_barplots r07_figure3_pdp_ternary \
         r08_figureS_pdp_absolute_concentrations r09_figureS_pdp_absolute_concentrations_top5 \
         r10_figure1_concept_scenarios r11_figure5_absolute_vs_rfr_changes \
         r12_figureS_catchment_attribute_correlations; do
  echo "$(date +%T) $r"
  "$RSCRIPT" "$r.R" > "$OUT/$r.log" 2>&1 || { echo "FAILED: $r, see $OUT/$r.log"; exit 1; }
done
rm -rf "$TMP"
echo "Done. Figures are in figures/, results in output_data/."
