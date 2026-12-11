# =====================================================================
# Diagnostics based on machine-learning methods (Step 7)
# Autoencoders
# Option sw_code_ml (Additional_Functions.r) for the code 999.99 in the
# input; with "missing", na.omit() drops these EPCs (section 3).
# =====================================================================
rm(list = ls())
graphics.off()

# ---------------------------------------------------------------------
# Load required libraries and set working directory
# ---------------------------------------------------------------------
library(this.path)   # Resolve script path for reproducible working directory
setwd(this.dir()) 
library(bit64)
library(data.table)
library(devEMF)      # Vector graphics export (EMF) if needed for figures
library(fst)         # Fast I/O for large tables
library(caret)       # ML utilities (resampling/metrics); not used directly below
library(reticulate)  # R <-> Python interface (PyOD)
library(ggplot2)     # Visualization (diagnostics, histograms)
library(fastDummies) # Efficient one-hot/dummy encoding
library(dplyr)       # Data manipulation verbs
source("Additional_Functions.r")  # Load custom helpers (if used downstream)
                # Set wd to the directory of the current script


# ---------------------------------------------------------------------
# Define input and output file paths
# ---------------------------------------------------------------------
input_file_fst    <- "./Data/Step6_ML_outlier_detection.fst"      # Source table (EIF output)
output_file_fst   <- "./Data/Step7_ML_outlier_detection.fst"      # Annotated table with AE flags
output_file_rdata <- "./Data/Step7_ML_outlier_detection.Rdata"    # RData (model + design matrix)
output_file_csv <- "./Data/Step7_ML_outlier_detection.csv"    

# ---------------------------------------------------------------------
# 1. Data import
# ---------------------------------------------------------------------
# Load preprocessed dataset for ML diagnostics; halt if missing to avoid silent failures.
if (file.exists(input_file_fst)) {
  message("Loading data from .fst file")
  dts <- read_fst(input_file_fst, as.data.table = FALSE)
} else {
  stop("The .fst file was not found: ", input_file_fst)
}

# Working copy for downstream diagnostics and warnings
# - Keep original 'dts' intact; mutate 'dts_warn' with scores/flags only.
dts_warn <- dts

# ---------------------------------------------------------------------
# 2. Variable selection for the predictive algorithm
# ---------------------------------------------------------------------
# Specify numerical and categorical features used downstream in the autoencoder.
num_vars <- c(
  "SupUtileRisc", "SupUtileRaff", "VolLordoRisc", "VolLordoRaff",
  "SupDisperd", "rapporto_sv", "a_sol_est_a_sup_utile", "y_ie",
  "ep_gl_nren", "ep_gl_ren", "ep_h_nd", "emissioni_co2", "energia_esportata",
  "cons_EnergElettr", "cons_GasNatur", "cons_GPL", "cons_Carbone", "cons_Gasolio",
  "cons_BioSolide", "cons_BioLiquide", "cons_Fotovolt", "cons_SolTermico",
  "cons_TeleRisc", "ci_efficienza_media", "ce_efficienza_media", "pa_efficienza_media",
  "ci_epren", "ci_epnren", "ce_epren", "ce_epnren", "pa_epren", "pa_epnren"
)
cat_vars <- c(
  "zona_climatica", "oggetto_attestato", "AnnoCostruzione",
  "nuova_costruzione", "passaggio_proprieta", "locazione",
  "ristrutturazione_importante", "riqualificazione_energetica",
  "classe_energetica", "groupLabel"
)

# ---------------------------------------------------------------------
# 3. Build design matrix for the autoencoder (dummy encoding for factors)
# ---------------------------------------------------------------------
# - Collapse sparse 'group_label' levels to 'Other' to stabilize learning.
# - Ensure categorical variables are factors; keep numeric variables unchanged.
# - Select only the variables required by the model; keep a key ('cod_ape') for merging.
# Input of the autoencoder. The option sw_code_ml (Additional_Functions.r)
# decides how the code 999.99 of sw_code_eff() enters: as a number, as a
# missing value (na.omit() below then drops these EPCs; W4_S4 missing,
# counted as 0 by Step 8) or as 0.
dts_model <- sw_code_ml_input(dts_warn, num_vars)
dts_autoenc_base <- dts_model %>%
  mutate(
    groupLabel = ifelse(
      group_label %in% names(which(table(group_label) < 1000)),
      "Other", as.character(group_label)
    ),
    groupLabel = droplevels(factor(groupLabel)),
    classe_energetica = factor(classe_energetica, order = FALSE)
  ) %>%
  select(all_of(c("cod_ape", num_vars, cat_vars)))

# Identify factor columns for dummy encoding (reference level removed to avoid collinearity)
fac_cols <- names(dts_autoenc_base %>% select(where(is.factor)))

dts_autoenc <- dummy_cols(
  dts_autoenc_base,
  select_columns = fac_cols,
  remove_first_dummy = TRUE,
  remove_selected_columns = TRUE
)
dts_autoenc$cod_ape <- dts_warn$cod_ape

# Drop incomplete rows (training requires full cases)
dts_autoenc <- na.omit(dts_autoenc)

# ---------------------------------------------------------------------
# 4. Create and configure PyOD environment
# ---------------------------------------------------------------------
venv_name <- "pyod_env"
if (!virtualenv_exists(venv_name)) {
  virtualenv_create(venv_name)
  py_install(
    packages = c("sympy==1.12", "numpy==1.23.5", "pyod",
                 "tensorflow-cpu==2.12.0", "torch", "tqdm"),
    envname = venv_name, pip = TRUE
  )
}
use_virtualenv(venv_name, required = TRUE)

# Silence Python stdout/stderr to keep the R session clean
py_run_string("
import os
os.environ['TORCHDYNAMO_DISABLE'] = '1'
import sys
class DevNull:
    def write(self, msg): pass
    def flush(self): pass
sys.stdout = DevNull()
sys.stderr = DevNull()
")

# Optional: list available PyOD models (for auditing/reproducibility)
get_pyod_models <- function() {
  py_run_string("
import pkgutil
import pyod.models
pyod_model_list = [name for _, name, _ in pkgutil.iter_modules(pyod.models.__path__)]
")
  return(py$pyod_model_list)
}
available_models <- get_pyod_models()
print(available_models)

# ---------------------------------------------------------------------
# 5. Import PyOD modules
# ---------------------------------------------------------------------
pyod        <- import("pyod")
np          <- import("numpy")
AutoEncoder <- import("pyod.models.auto_encoder")$AutoEncoder

# ---------------------------------------------------------------------
# 6. Train Autoencoder (PyOD)
# ---------------------------------------------------------------------
# Hyperparameters:
# - epoch_num: number of training epochs
# - batch_size: mini-batch size
# - contamination: expected fraction of outliers (used for thresholding)
AutoEnc <- AutoEncoder(
  epoch_num    = 30L,
  batch_size   = 32L,
  contamination = 0.10
)
params <- AutoEnc$get_params()
print(params)

# Train the model
cat("Training AutoEncoder...\n")
X <- as.matrix(dts_autoenc %>% select(-cod_ape))
set.seed(109283)  # Fix initialization for reproducibility on the R side
system.time({
  AutoEnc$fit(X)
})
cat("Training completed!\n")
reticulate::py_save_object(AutoEnc, "./Models/AutoEnc_model.pkl")

# ---------------------------------------------------------------------
# 7. Retrieve scores and map to discrete categories
# ---------------------------------------------------------------------
# - labels_: 1 = outlier, 0 = inlier (not used directly)
# - decision_scores_: higher means more anomalous
scores <- AutoEnc$decision_scores_

# Merge scores back to the working table (left join by key)
sub_autoenc <- dts_autoenc %>%
  mutate(autoenc_score = as.numeric(scores)) %>%
  select(cod_ape, autoenc_score)

dts_warn <- dts_warn %>%
  left_join(sub_autoenc, by = "cod_ape") %>%
  mutate(
    # Map continuous scores into discrete categories (0–3) via fixed cut points.
    W4_S4 = cut(
      autoenc_score,
      breaks = c(0, 10, 13, 16, +Inf),
      labels = c(0, 1, 2, 3),
      right = TRUE, include.lowest = TRUE
    ),
    W4_S4 = as.numeric(as.character(W4_S4))
  ) %>%
  select(-autoenc_score) %>%
  as.data.frame()

# Optional checks
table(dts_warn$W4_S4)
# table(dts_warn$W4_S4, dts_warn$W3_S4)  # Agreement with EIF if available

# ---------------------------------------------------------------------
# 8. Export
# ---------------------------------------------------------------------
# Persist trained model and annotated dataset for downstream use.
write_fst(dts_warn, output_file_fst, compress = 50)
save(dts_warn, dts_autoenc, sub_autoenc, file = output_file_rdata)
fwrite(x = dts_warn, file = output_file_csv, sep = ",", showProgress = TRUE, compress = "none")



# =====================================================================
#  Reload results for subsequent analysis and visualization
# =====================================================================
rm(list = ls())
graphics.off()

# ---------------------------------------------------------------------
# 1. Load required libraries and set working directory
# ---------------------------------------------------------------------
library(this.path)
library(devEMF)
library(fst)
library(caret)
library(reticulate)
library(ggplot2)
library(dplyr)

setwd(this.dir())
source("Additional_Functions.r")

# ---------------------------------------------------------------------
# 2. Data import (reload saved objects)
# ---------------------------------------------------------------------
input_file_rdata <- "./Data/Step7_ML_outlier_detection.Rdata"
load(file = input_file_rdata)
AutoEnc <- reticulate::py_load_object("./Models/AutoEnc_model.pkl")

# ---------------------------------------------------------------------
# 3. Data visualization (score distribution)
# ---------------------------------------------------------------------
vert_lines <- data.frame(
  thr = c(10, 13, 16),
  col = c("red", "darkgreen", "purple")
)
p1 <- ggplot(sub_autoenc, aes(x = autoenc_score)) +
  geom_histogram(fill = "navy", color = "white", bins=30) +
  scale_x_continuous(limits=c(0,50), breaks=c(0, 2.5, 5, 10, 13, 16, 20, 25, 50,75)) +
  scale_y_continuous(trans=scales::log1p_trans(), labels = scales::label_log(signed=F),
                     breaks=10^(0:6), limits=c(0,10^6)) +
  geom_vline(data = vert_lines,
             aes(xintercept = thr, color = col),
             linetype = "dashed", alpha=0.7,
             linewidth = 1.1, show.legend=F) +
  scale_color_identity() +  
  labs(
    x = "Reconstruction error",
    y = "Absolute frequency (n)",
    title = "Autoencoder (PyOD)"
  ) +
  theme_bw()

dev.new()
plot(p1)

tiff(file = "./Figures/AE_hist_anomalyScore.tiff",
     compress = "zip", width = 4000, height = 3000, res = 600)
plot(p1)
dev.off()

# Quick diagnostics
table(dts_warn$W4_S4)
prop.table(table(dts_warn$W4_S4))
