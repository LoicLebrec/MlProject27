# ML project, group 27

Prediction of the target for the 75,070 persons of the test set.
Final model: LightGBM, one model for everyone (`scripts/07_lightgbm.R`).

## Files at the root

- `report.pdf`: the report
- `predictions.csv`: predictions on the test set (`person_id,target`)
- `estimate.txt`: expected R² of these predictions on new data

## Running the code

R 4.x, from this folder (the one holding `scripts/`). The data files of the
project are in `data/`; the external INSEE file
(*Comparateur de territoires*) is in `data/external/comparateur.csv`. No package is installed by the code. Packages:
data.table, ggplot2, scales, ranger, lightgbm, xgboost, shapviz, recipes,
brulee (with torch), future.apply.

| Script | What it does | Output |
|---|---|---|
| `00_load_data.R` | Reads the data (codes kept as text); sourced by 01-04 | |
| `01_descriptive_stats.R` | Descriptive statistics | `outputs/` |
| `02_sanity_checks.R` | Consistency checks of the data | `outputs/sanity_problems.csv` |
| `03_descriptive_plots.R` | Target, age pyramid, map | `outputs/figures/` |
| `04_build_features.R` | Feature table, one row per person | `outputs/features/` |
| `05_random_forest.R` | Random forest (reference model), tuning | `outputs/models/rf_*` |
| `06_neural_net.R` | Neural network, tuning | `outputs/models/nn_*` |
| `07_lightgbm.R` | **Final model**: tuning, CV estimate, predictions, assessment | `outputs/models/lgb_*`, `predictions.csv`, `estimate.txt` |
| `08_xgboost.R` | XGBoost, for comparison | `outputs/models/xgb_*` |
| `09_stacking.R` | Stacking of XGBoost, random forest and elastic net (needs 05 and 08) | `outputs/models/stack_*` |
| `10_make_zip.R` | Submission zip, run last | `ml-project-group-27.zip` |

Run them in order: `Rscript scripts/04_build_features.R`, then any of 05-08
(07 takes about 20 minutes), 09 after 05 and 08, and 10 last. 01-03 are optional.
