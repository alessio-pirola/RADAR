# RADAR – EPC: code of the warning system

R code of the record-level warning system for the Energy Performance Certificates (EPCs) of the Lombardy Region, issued with the CENED+2 software. The checks are described in the [technical guide to the checks](https://alessio-pirola.github.io/RADAR/epc/).

The code assigns to each certificate the penalties of the checks and the overall score `Wtot`. The score indicates which certificates deserve a check; it does not establish that a certificate is wrong.

## Contents

| File or folder | Content |
|---|---|
| `Additional_Functions.r` | Functions of the checks and options shared by all the steps |
| `Step1_Data_Preprocessing.r` | Import, selection and cleaning of the CENED+2 export |
| `Step2_Univariate_Diagnostics.r` | Univariate checks (`W*_S1`) |
| `Step3_Bivariate_Diagnostics.r` | Cross-variable checks (`W*_S2`) |
| `Step4_Controlli_Modelli_Regressione.r` | Regression-based checks (`W1_S3`–`W5_S3`) |
| `Step5_Controlli_con_xgboost.r` | XGBoost checks (`W6_S3`, `W7_S3`) |
| `Step6_Controlli_outlier_EIF.r` | Extended Isolation Forest (`W1_S4`) |
| `Step7_Controlli_outlier_autoencoder.r` | Autoencoder (`W2_S4`) |
| `Step8_Dati_finali.r` | Step scores, overall score `Wtot` and final dataset |
| `Data/` | Input file and datasets written by the steps (no data are included) |
| `Figures/` | Figures written by Steps 3 and 5–8 |
| `Docs/` | Table written by Step 4 |
| `Models/` | Models saved by Steps 6 and 7 |

In the step scores computed by Step 8, the two XGBoost checks (`W6_S3`, `W7_S3`) are counted in Step 3 together with the regressions, and Step 4 includes the Extended Isolation Forest and the autoencoder (`W1_S4`, `W2_S4`). The technical guide uses the same codes; the dashboard uses earlier codes for these four checks:

| Check | Code in this code and in the technical guide | Code in the dashboard |
|---|---|---|
| XGBoost 1 | `W6_S3` | `W1_S4` |
| XGBoost 2 | `W7_S3` | `W2_S4` |
| Extended Isolation Forest | `W1_S4` | `W3_S4` |
| Autoencoder | `W2_S4` | `W4_S4` |

## Requirements

- **R**, with the packages bit64, caret, data.table, devEMF, dplyr, fastDummies, forcats, fst, ggplot2, gt, h2o, haven, lubridate, readstata13, reticulate, scales, stringr, this.path and xgboost (DescTools only for the checks left as comments at the end of Steps 5 and 6). Step 3 registers the Calibri font with `windowsFonts()`, which exists only in R for Windows.
- **Java**, required by h2o (Step 6). Step 6 starts h2o with 16 GB of memory and 12 threads; both values can be changed in the call to `h2o.init()`.
- **Python 3**, used through reticulate (Step 7). At the first run, Step 7 creates the virtual environment `pyod_env` and installs sympy 1.12, numpy 1.23.5, pyod, tensorflow-cpu 2.12.0, torch and tqdm. The Python version must support numpy 1.23.5 (for example, Python 3.10).

## Data

No data are included in this repository. The input is the dataset *Database CENED+2 – Certificazione ENergetica degli EDifici*, published by Regione Lombardia on its open data portal (<https://www.dati.lombardia.it>). Step 1 reads it in CSV format from `Data/20250623_CENED_2_Georef.csv` (the name is set at the top of the script), with the field names in lower case (for example, `cod_ape`).

## How to run

Run the scripts in order, from Step 1 to Step 8, for example with `source()` in RStudio or with `Rscript` from this folder. Each script sets the working directory to its own folder (`setwd(this.dir())`), reads the output of the previous step from `Data/` and writes its own output there. The final dataset is `Data/Final_dataset_with_Wvariables.Rdata`, also saved as CSV.

The random seeds of XGBoost (Step 5), of the Extended Isolation Forest (Step 6) and of the R side of the autoencoder (Step 7) are fixed in the scripts. The versions of pyod and torch are not fixed, so the results of Step 7 may vary slightly with the installed versions.

## Options

The default values are those used for the results reported in the technical guide.

| Option | Script | Values |
|---|---|---|
| `sv_rule` | Step 2 | S/V limits of `W3_S1`: `"statistical"` (default) or `"valle_aosta"` |
| `w8_boiler_rule` | Step 2 | Limits for the boilers of autonomous systems in `W8a_S1` and `W8b_S1`: `"statistical"` (default) or `"region"` |
| `yie_rule3` | Step 3 | Rule 3 of `W10_S2`: `"law"` (default), `"old"` (buildings constructed after 2006, limit 0.30) or `"none"` |
| `yie_ims` | Step 3 | Summer irradiance by province used by `W10_S2` (Lombardy by default; for another region, its own values) |
| `sw_code_ml` | `Additional_Functions.r` | Treatment of the code 999.99 in Steps 5–7: `"zero"` (default), `"number"` or `"missing"` |

## Authors

Marco Sandri, Alessio Pirola, Paola Zuccolotto (University of Brescia). To cite this work, see [How to cite](../../README.md#how-to-cite) in the main README of the repository.
