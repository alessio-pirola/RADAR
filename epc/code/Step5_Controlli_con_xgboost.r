# =====================================================================
# Diagnostics based on machine-learning methods (Step 5)
# Dummy encoding limited to the categorical variables of sel_vars, so
# that cod_ape is never encoded (see cat_sel_vars, section 2). Option
# sw_code_ml (Additional_Functions.r) for the code 999.99 in the input of
# the models (end of section 2).
# =====================================================================
rm(list = ls())
graphics.off()

# ---------------------------------------------------------------------
# Load required libraries
# ---------------------------------------------------------------------
library(this.path)
library(bit64)
library(data.table)
library(devEMF)
library(fst)
library(caret)
library(xgboost)
library(ggplot2)
library(fastDummies)
library(dplyr)

# ---------------------------------------------------------------------
# Set working directory and load additional functions
# ---------------------------------------------------------------------
setwd(this.dir())
source("Additional_Functions.r")

# Utility: remove rows containing Inf or NA and track dropped indices
na.inf.omit <- function(data) {
  inf_rows <- apply(data, 1, function(x) any(is.infinite(x) | is.na(x)))
  clean_data <- data[!inf_rows, ]
  attr(clean_data, "inf.action") <- which(inf_rows)
  return(clean_data)
}

# ---------------------------------------------------------------------
# Define input and output file paths
# ---------------------------------------------------------------------
input_file_fst    <- "./Data/Step4_regression_diagnostics.fst"
output_file_fst   <- "./Data/Step5_ML_diagnostics.fst"
output_file_rdata <- "./Data/Step5_ML_diagnostics.Rdata"
output_file_csv <- "./Data/Step5_ML_diagnostics.csv"

# =====================================================================
# 1. Data import
# =====================================================================
if (file.exists(input_file_fst)) {
  message("Loading data from .fst file")
  dts <- read_fst(input_file_fst, as.data.table = FALSE)
} else {
  stop("The .fst file was not found: ", input_file_fst)
}

# Working copy for downstream diagnostics and warnings
dts_warn <- dts

# =====================================================================
# 2. Variable selection for the predictive algorithm
# =====================================================================
sel_vars <- c(
  # Target
  "ep_gl_nren",
  # Building characteristics
  "AnnoCostruzione", "SupUtileRisc", "VolLordoRisc",
  "SupDisperd", "rapporto_sv", "ep_h_nd",
  # Main plant systems
  "ci_tipo_impianto_1", "ci_anno_installazione_1",
  "ci_vettore_energetico_1", "ci_efficienza_media",
  "pa_tipo_impianto", "pa_vettore_energetico",
  "pa_efficienza_media", "pfr_tipo_impianto_1",
  "pfr_vettore_energetico_1",
  # Other
  "zona_climatica", "oggetto_attestato", "emissioni_co2"
)
# Optional check: variables requested but missing from the source table
# sel_vars[!(sel_vars %in% names(dts_warn))]

# Categorical variables of sel_vars, the only columns encoded as dummies
# in 3a (3b starts from the encoded xgb_data1). Without select_columns,
# dummy_cols() encodes every character or factor column it receives, and
# the data of 3a also contain cod_ape, the key that section 8 uses to join
# W1_S4 and W2_S4 back to dts_warn: dummy_cols() would turn cod_ape, when
# it is character, into one column per EPC and remove it. With
# select_columns the encoding does not depend on the type of cod_ape.
# Factors are encoded in the order of their levels, one column per level
# (remove_first_dummy = FALSE): see oggetto_attestato in Step 1.
cat_sel_vars <- sel_vars[sapply(dts_warn[, sel_vars], function(x) is.character(x) | is.factor(x))]

# Input of the models. The option sw_code_ml (Additional_Functions.r)
# decides how the code 999.99 of sw_code_eff() in ci_efficienza_media and
# pa_efficienza_media enters: as a number, as a missing value (XGBoost
# handles missing values, so these EPCs stay in the models) or as 0.
dts_model <- sw_code_ml_input(dts_warn, sel_vars)



###############################################################################################
# XGBoost No. 1
###############################################################################################

# =====================================================================
# 3a. Feature engineering and one-hot encoding
# =====================================================================
xgb_data1 <- dts_model %>%
  dplyr::select(cod_ape, dplyr::all_of(sel_vars)) %>%
  dplyr::mutate(across(where(is.numeric), ~ replace(.x, is.infinite(.x), NA))) %>%
  dplyr::filter(ep_gl_nren > 0) %>%
  fastDummies::dummy_cols(select_columns = cat_sel_vars, remove_first_dummy = FALSE, remove_selected_columns = TRUE) %>%
  mutate(log_ep_gl_nren = log10(ep_gl_nren+1) ) %>%
  relocate(log_ep_gl_nren, .before = 2) %>%
  select(-ep_gl_nren) %>%
  as.data.frame()

# =====================================================================
# 4a. Train/test split for XGBoost
# =====================================================================
set.seed(43468)
train_index <- createDataPartition(xgb_data1$log_ep_gl_nren, p = 0.5, list = FALSE)

xgb_vars1 <- names(xgb_data1)
X_train <- xgb_data1[ train_index, xgb_vars1[-c(1, 2)]]
y_train <- xgb_data1[ train_index, xgb_vars1[ 2]]
X_test  <- xgb_data1[-train_index, xgb_vars1[-c(1, 2)]]
y_test  <- xgb_data1[-train_index, xgb_vars1[ 2]]

# =====================================================================
# 5a. Model training (XGBoost) with early stopping
# =====================================================================
# Convert to DMatrix
dtrain <- xgb.DMatrix(data = as.matrix(X_train), label = y_train)
dtest  <- xgb.DMatrix(data = as.matrix(X_test),  label = y_test)

# XGBoost parameters optimized for performance and speed
params <- list(
  objective = "reg:squarederror",
  eval_metric = "rmse",
  max_depth = 6,
  eta = 0.1,
  subsample = 0.8,
  colsample_bytree = 0.8,
  min_child_weight = 1,
  gamma = 0
)

# Training
xgb_model1 <- xgb.train(
  params = params,
  data = dtrain,
  nrounds = 1000,
  watchlist = list(train = dtrain, test = dtest),
  early_stopping_rounds = 50,
  verbose = 1,
  print_every_n = 100
)

# =====================================================================
# 6a. Variable importance, prediction and performance evaluation
# =====================================================================

# Variable importance
importance_matrix1 <- xgb.importance(feature_names = colnames(X_train), 
                                    model = xgb_model1)
dev.new()
xgb.ggplot.importance(importance_matrix1) +
         theme(legend.position = "none")

emf(file = "./Figures/vimp_xgboost1.emf", width = 8, height = 16, family = "Arial")
xgb.ggplot.importance(importance_matrix1)  +
         theme(legend.position = "none")
dev.off()

# Predictions
train_pred <- predict(xgb_model1, dtrain)
test_pred  <- predict(xgb_model1, dtest)

# Metrics
train_rmse <- sqrt(mean((y_train - train_pred)^2, na.rm = TRUE))
test_rmse  <- sqrt(mean((y_test - test_pred)^2,  na.rm = TRUE))
train_mae  <- mean(abs(y_train - train_pred), na.rm = TRUE)
test_mae   <- mean(abs(y_test - test_pred),  na.rm = TRUE)
train_r2   <- cor(y_train, train_pred)^2
test_r2    <- cor(y_test,  test_pred)^2

# Summary table
results1 <- data.frame(
  Metric = c("RMSE", "MAE", "R²"),
  Train  = c(train_rmse, train_mae, train_r2),
  Test   = c(test_rmse,  test_mae,  test_r2)
)

print("=== MODEL RESULTS ===")
print(results1)

# =====================================================================
# 7a. Penalty assignment based on relative prediction error
#    (retrain on full data for warning generation)
# =====================================================================
# Penalty thresholds (percent) and corresponding penalty levels
thresholds1 <- c(2.5, 5, 10)
penalties1  <- c(1,  2,  3)

# For warning generation, model on log10(ep_gl_nren)
X_all <- xgb_data1[, xgb_vars1[-c(1, 2)]]
y_all <- xgb_data1[, xgb_vars1[ 2]]
xgb_data_all  <- xgb.DMatrix(data = as.matrix(X_all), label = y_all)

# Retrain on the full design matrix
xgb_model1 <- xgb.train(
  params = params,
  data = xgb_data_all,
  nrounds = 1000,
  watchlist = list(train = xgb_data_all),
  early_stopping_rounds = 50,
  verbose = 1,
  print_every_n = 100
)

# Full-sample predictions
xgb_data1$y_hat <- predict(xgb_model1, xgb_data_all)

# Relative absolute error (%) and penalty mapping
xgb_data1 <- xgb_data1 %>%
  dplyr::mutate(
    err_pct  = 100 * abs((y_hat - y_all) / y_all),
    tmp_warn1 = step4_warn_resid_errpct(err_pct, thresholds = thresholds1, penalty = penalties1)
  )


###############################################################################################
# XGBoost No. 2
###############################################################################################

# =====================================================================
# 3b. Feature engineering and one-hot encoding
# =====================================================================
xgb_data2 <- xgb_data1 %>% select(-emissioni_co2, -ep_h_nd, -y_hat, -err_pct, -tmp_warn1)

# =====================================================================
# 4b. Train/test split for XGBoost
# =====================================================================
set.seed(43468)
train_index <- createDataPartition(xgb_data2$log_ep_gl_nren, p = 0.5, list = FALSE)

xgb_vars2 <- names(xgb_data2)
X_train <- xgb_data2[ train_index, xgb_vars2[-c(1, 2)]]
y_train <- xgb_data2[ train_index, xgb_vars2[ 2]]
X_test  <- xgb_data2[-train_index, xgb_vars2[-c(1, 2)]]
y_test  <- xgb_data2[-train_index, xgb_vars2[ 2]]


# =====================================================================
# 5b. Model training (XGBoost) with early stopping
# =====================================================================
# Convert to DMatrix
dtrain <- xgb.DMatrix(data = as.matrix(X_train), label = y_train)
dtest  <- xgb.DMatrix(data = as.matrix(X_test),  label = y_test)

# XGBoost parameters optimized for performance and speed
params <- list(
  objective = "reg:squarederror",
  eval_metric = "rmse",
  max_depth = 6,
  eta = 0.1,
  subsample = 0.8,
  colsample_bytree = 0.8,
  min_child_weight = 1,
  gamma = 0
)

# Training
xgb_model2 <- xgb.train(
  params = params,
  data = dtrain,
  nrounds = 1000,
  watchlist = list(train = dtrain, test = dtest),
  early_stopping_rounds = 50,
  verbose = 1,
  print_every_n = 100
)

# =====================================================================
# 6b. Variable importance, prediction and performance evaluation
# =====================================================================

# Variable importance
importance_matrix2 <- xgb.importance(feature_names = colnames(X_train), 
                                     model = xgb_model2)
dev.new()
xgb.ggplot.importance(importance_matrix2) +
         theme(legend.position = "none")

emf(file = "./Figures/vimp_xgboost2.emf", width = 8, height = 16, family = "Arial")
xgb.ggplot.importance(importance_matrix2)  +
         theme(legend.position = "none")
dev.off()

# Predictions
train_pred <- predict(xgb_model2, dtrain)
test_pred  <- predict(xgb_model2, dtest)

# Metrics
train_rmse <- sqrt(mean((y_train - train_pred)^2, na.rm = TRUE))
test_rmse  <- sqrt(mean((y_test - test_pred)^2,  na.rm = TRUE))
train_mae  <- mean(abs(y_train - train_pred), na.rm = TRUE)
test_mae   <- mean(abs(y_test - test_pred),  na.rm = TRUE)
train_r2   <- cor(y_train, train_pred)^2
test_r2    <- cor(y_test,  test_pred)^2

# Summary table
results2 <- data.frame(
  Metric = c("RMSE", "MAE", "R²"),
  Train  = c(train_rmse, train_mae, train_r2),
  Test   = c(test_rmse,  test_mae,  test_r2)
)

print("=== MODEL RESULTS ===")
print(results2)


# =====================================================================
# 7b. Penalty assignment based on relative prediction error
#    (retrain on full data for warning generation)
# =====================================================================
# Penalty thresholds (percent) and corresponding penalty levels
thresholds2 <- c(25, 35, 45)
penalties2  <- c(1,  2,  3)

# For warning generation, model on log10(ep_gl_nren)
X_all <- xgb_data2[, xgb_vars2[-c(1, 2)]]
y_all <- xgb_data2[, xgb_vars2[ 2]]
xgb_data_all  <- xgb.DMatrix(data = as.matrix(X_all), label = y_all)

# Retrain on the full design matrix
set.seed(26482)
xgb_model2 <- xgb.train(
  params = params,
  data = xgb_data_all,
  nrounds = 1000,
  watchlist = list(train = xgb_data_all),
  early_stopping_rounds = 100,
  verbose = 1,
  print_every_n = 100
)

# Full-sample predictions
xgb_data2$y_hat <- predict(xgb_model2, xgb_data_all)

# Relative absolute error (%) and penalty mapping
xgb_data2 <- xgb_data2 %>%
  dplyr::mutate(
    err_pct  = 100 * abs((y_hat - y_all) / y_all),
    tmp_warn2 = step4_warn_resid_errpct(err_pct, thresholds=thresholds2, penalty=penalties2)
  )


# =====================================================================
# 8. Merge penalties back to the full dataset
#    Non-modeled records receive 0
# =====================================================================

# Merge penalties back to the full dataset; non-modeled records receive 0
dts_warn <- dts_warn %>%
  dplyr::left_join(xgb_data1 %>% dplyr::select(cod_ape, tmp_warn1), by = "cod_ape") %>%
  dplyr::left_join(xgb_data2 %>% dplyr::select(cod_ape, tmp_warn2), by = "cod_ape") %>%
  dplyr::mutate(W1_S4 = ifelse(is.na(tmp_warn1), 0, tmp_warn1),
                W2_S4 = ifelse(is.na(tmp_warn2), 0, tmp_warn2)
  ) %>%
  dplyr::select(-tmp_warn1, -tmp_warn2)

# Optional sanity checks
# table(dts_warn$W1_S4, dts_warn$W2_S4)
# prop.table(table(dts_warn$W1_S4))
# prop.table(table(dts_warn$W2_S4))

# =====================================================================
# 9. Export
# =====================================================================
write_fst(dts_warn, output_file_fst, compress = 50)
save(dts_warn, 
     xgb_model1, xgb_data1, results1, importance_matrix1, thresholds1, penalties1,
     xgb_model2, xgb_data2, results2, importance_matrix2, thresholds2, penalties2,
     file = output_file_rdata)
fwrite(x = dts_warn, file = output_file_csv, sep = ",", showProgress = TRUE, compress = "none")


# library(DescTools)
# SpearmanRho(dts_warn$W1_S4, dts_warn$W2_S4, conf.level = 0.95)
# cor.test(dts_warn$W1_S4, dts_warn$W2_S4)


