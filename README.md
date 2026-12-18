# enbgeoshift

R package and reproducible analysis scripts for "When Random Splits Mislead:
Prediction and Uncertainty for Unseen Building Geometries".

Using the Energy Efficiency (ENB2012) dataset, the analysis compares six
regression methods under 100 repeated random 80/20 train-test splits and
leave-one-geometry-out (LOGO) cross-validation. It evaluates predictive
performance on unseen building geometries, examines the posterior predictive
uncertainty and interval coverage of Bayesian additive regression trees
(BART), and investigates how prediction error relates to the nearest training
geometry.

All settings are defined in `config/protocol.yml` (protocol version 0.3.0).

## Contents

| Folder or file | Content |
|---|---|
| `R/` | Package functions: data reading, splits, tuning, model fitting, metrics, statistical tests and uncertainty summaries |
| `tests/testthat/` | Unit tests, including checks that held-out rows are never used for fitting or tuning |
| `config/protocol.yml` | Variables, geometry definition, grids, seeds and evaluation settings |
| `ENB-data/` | The Energy Efficiency dataset |
| `scripts/` | Scripts 1 to 7 that produce all results, tables and figures |
| `run_all.R` | Runs the scripts in order |
| `results/0.3.0/` | Saved results of protocol 0.3.0 |

## Requirements

The results were produced with R 4.6.2 and these package versions:

| Package | Version |
|---|---|
| dbarts | 0.9.34 |
| glmnet | 5.1 |
| ranger | 0.18.0 |
| xgboost | 3.2.1.1 |
| readxl | 1.5.0.1 |
| withr | 3.0.3 |
| yaml | 2.3.12 |
| ggplot2 | 4.0.3 |
| devtools | any recent version |
| testthat | 3.3.2 (unit tests only) |

## Data

The Energy Efficiency dataset is included as `ENB-data/ENB2012_data.xlsx`
under the Creative Commons Attribution 4.0 International (CC BY 4.0) licence.
Source: Tsanas, A. and Xifara, A. (2012). Energy Efficiency [Dataset]. UCI
Machine Learning Repository. https://doi.org/10.24432/C51307.

Script 1 verifies that the dataset contains 768 observations, organised into
12 geometries with 64 observations each, and prints the file's MD5 checksum.

## How to run

Open the package directory in R (e.g., as an RStudio project) and run:

```r
source("run_all.R")
```

By default (`refit <- FALSE` in `run_all.R`), the scripts reuse the saved
model results in `results/0.3.0` and rebuild all tables and figures in a few
minutes. Set `refit <- TRUE` to refit all models; this takes many hours and
overwrites the saved results.

To run the unit tests:

```r
devtools::test()
```

## Scripts and outputs

All outputs are written to `results/0.3.0/`.

| Script | What it does | Main outputs |
|---|---|---|
| `1_prepare_data.R` | Reads the data and checks the 12 geometries | Printed check only |
| `2_random_split.R` | Fits all models on 100 random 80/20 splits | `80_20_split/<method>_all_results.csv`, `_predictions.csv`, `_cv_mse.csv` |
| `3_logo_models.R` | Fits all models with LOGO validation | `geometry/<method>_all_results.csv`, `_predictions.csv`, `_cv_mse.csv` |
| `4_stat_analysis.R` | Summary tables, corrected resampled t-test with Holm adjustment (BART vs XGBoost, random splits only), BART uncertainty summaries | `tables/`, `<design>/coverage/` |
| `5_figures.R` | Figures of the LOGO results, including the BART failure cases (Fig. 4) | `figures/` |
| `6_nearest_geometry.R` | Nearest-geometry distances and their correlation with BART error | `geometry/geometry_mean_loads.csv`, `geometry/nearest_geometry*.csv`, `figures/` |
| `7_supplementary.R` | Tables of the Electronic Supplementary Material | `tables/supplementary/` |

The file names in `tables/supplementary/` follow an earlier numbering. They
match the ESM tables as follows:

| File | ESM table |
|---|---|
| `table_S2_r2_by_geometry.csv` | Table S1 |
| `table_S4_rmse_spread.csv` | Table S2 |
| `table_S1_bart_by_geometry.csv` | Table S3 |
| `table_S3_nearest_geometry.csv` | Table S4 |

## Licence

Code: MIT. See `LICENSE.md`. Data: CC BY 4.0 (see Data).
