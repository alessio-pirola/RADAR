# Data

No data are included in this repository.

Put here the CSV file of the dataset *Database CENED+2 – Certificazione ENergetica degli EDifici* (open data portal of Regione Lombardia, <https://www.dati.lombardia.it>) as `20250623_CENED_2_Georef.csv`, with the field names in lower case. The name is set at the top of `Step1_Data_Preprocessing.r`. Each step writes its output to this folder:

| Step | Files |
|---|---|
| 1 | `Step1_data_raw.fst` (copy of the input), `Step1_data_clean` (`.fst`, `.csv`, `.dta`) |
| 2 | `Step2_univariate_diagnostics` (`.fst`, `.csv`) |
| 3 | `Step3_bivariate_diagnostics` (`.fst`, `.Rdata`, `.csv`) |
| 4 | `Step4_regression_diagnostics` (`.fst`, `.Rdata`, `.csv`) |
| 5 | `Step5_ML_diagnostics` (`.fst`, `.Rdata`, `.csv`) |
| 6 | `Step6_ML_outlier_detection` (`.fst`, `.Rdata`, `.csv`) |
| 7 | `Step7_ML_outlier_detection` (`.fst`, `.Rdata`, `.csv`) |
| 8 | `Final_dataset_with_Wvariables` (`.Rdata`, `.csv`) |
