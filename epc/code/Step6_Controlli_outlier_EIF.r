# =====================================================================
# Diagnostics based on machine-learning methods (Step 6)
# Extended Isolation Forests
# EPCs with missing values in the numerical variables (consumption items
# left empty by the software when heating is absent or simulated) are not
# used to train the forest and are not scored, as in the autoencoder of
# Step 7 (W1_S4 missing, counted as 0 by Step 8); step4_eif_frame() in
# Additional_Functions.r. Option sw_code_ml (Additional_Functions.r) for
# the code 999.99 in the input; with "missing" these EPCs are excluded as
# well (section 3).
# =====================================================================
rm(list = ls())
graphics.off()

# ---------------------------------------------------------------------
# Load required libraries and set working directory
# ---------------------------------------------------------------------
library(this.path)   # Resolve script path for reproducible working directory
library(bit64)
library(data.table)
library(devEMF)      # Vector graphics export (EMF) if needed for figures
library(fst)         # Fast serialization for large frames
library(caret)       # ML utilities (resampling/metrics); not used directly below
library(h2o)         # H2O framework (EIF training and scoring)
library(ggplot2)     # Visualization of score distributions (diagnostics)
library(dplyr)       # Data manipulation verbs

setwd(this.dir())                 # Set wd to the directory of the current script
source("Additional_Functions.r")  # Load custom helpers


# ---------------------------------------------------------------------
# Define input and output file paths
# ---------------------------------------------------------------------
input_file_fst    <- "./Data/Step5_ML_diagnostics.fst"    # Source for EIF input
output_file_fst   <- "./Data/Step6_ML_outlier_detection.fst"  # Table with EIF outputs
output_file_rdata <- "./Data/Step6_ML_outlier_detection.Rdata" # RData (model + frames)
output_file_csv <- "./Data/Step6_ML_outlier_detection.csv" 


# =====================================================================
# 1. Data import
# =====================================================================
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

# =====================================================================
# 2. Variable selection for the predictive algorithm
# =====================================================================
# Specify numerical and categorical features for EIF.
# Note: H2O handles categorical encoding internally upon as.h2o() conversion.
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

# Optional check: variables requested but missing from the source table
# num_vars[!(num_vars %in% names(dts_EIF))]

###############################################################################################
# Extended isolation forests
###############################################################################################

# =====================================================================
# 3. Feature engineering and one-hot encoding
# =====================================================================
# - Collapse sparse 'group_label' levels to 'Other' to stabilize EIF splits.
# - Ensure categorical variables are factors; keep numeric variables unchanged.
# - Select only the variables required by EIF (numeric + categorical).
# Input of the forest. The option sw_code_ml (Additional_Functions.r)
# decides how the code 999.99 of sw_code_eff() enters: as a number, as a
# missing value (these EPCs are then excluded like the other EPCs with
# missing values) or as 0.
dts_model <- sw_code_ml_input(dts_warn, num_vars)
dts_EIF <- dts_model %>%
  mutate(
    groupLabel = ifelse(
      group_label %in% names(which(table(group_label) < 1000)),
      "Other", as.character(group_label)),
     groupLabel = droplevels(factor(groupLabel)),
     classe_energetica = factor(classe_energetica, order=F)
  ) %>%
  select(all_of(c(num_vars, cat_vars)))

# EPCs with missing values in the numerical variables excluded, the same
# EPCs that the autoencoder of Step 7 drops
excluded  <- !complete.cases(dts_EIF[, num_vars])
eif_input <- step4_eif_frame(dts_EIF, excluded)
cat(sprintf("EPCs with missing values (excluded): %s; rows in the EIF: %s\n",
            sum(excluded), sum(eif_input$rows)))

# =====================================================================
# 4. Train Extended Isolation Forest
# =====================================================================
# Initialize H2O
# - Allocate sufficient memory and threads for reproducibility and speed.
h2o.init(max_mem_size = "16G", nthreads=12)

# Convert to H2O frame
# - H2O performs internal encoding of factors upon import.
# - Frame prepared by step4_eif_frame().
dts_h2o <- as.h2o(eif_input$frame)

# Train Extended Isolation Forest
# - ntrees: ensemble size (200) for stable score distribution.
# - sample_size: 65,536 rows per tree to capture global structure efficiently.
# - extension_level: p - 1 to allow fully general random hyperplanes (EIF).
# - seed: fixed for reproducibility of splits and scores.
EIF_fit <- h2o.extendedIsolationForest(
  training_frame = dts_h2o,
  ntrees = 200,
  sample_size = 65536,
  extension_level = ncol(dts_h2o) - 1,  
  seed = 987654
)

# Get anomaly scores
# - Higher 'anomaly_score' indicates shorter expected path length (more anomalous).
anomaly_score <- h2o.predict(EIF_fit, dts_h2o)
dts_score <- as.data.frame(anomaly_score)

# Optional checks
# - Inspect upper-tail quantiles to guide threshold selection.
# - Visualize distribution; narrow x-limits emphasize the critical range.
quantile(dts_score$anomaly_score, probs=c(0.90, 0.95, 0.975, 0.99))
hist(dts_score$anomaly_score, breaks=200, xlim=c(0.29,0.4))

# Scores back to all the rows (missing for the excluded EPCs)
score_all <- rep(NA_real_, nrow(dts_warn))
score_all[eif_input$rows] <- dts_score$anomaly_score

# Add scores to original dataframe
# - Map continuous scores into discrete categories (0–3) via fixed cut points.
# - Store final categorical flag in W1_S4; keep numeric score ephemeral.
dts_warn <- dts_warn %>%
  mutate(anomscore = score_all, 
         ascore_cat = cut(anomscore, breaks=c(0, 0.35, 0.4, 0.45, +Inf), labels=c(0,1,2,3)),
         W1_S4 = as.numeric(as.character(ascore_cat))) %>%
  select(-anomscore, -ascore_cat) %>%
  as.data.frame()

# Shut down H2O to release resources (non-interactive run)

# =====================================================================
# 5. Export
# =====================================================================
# Persist table with EIF-derived flags; also save model and design matrix for auditability.
write_fst(dts_warn, output_file_fst, compress = 50)
save(dts_warn, dts_EIF, dts_score, excluded,
     file = output_file_rdata)
h2o.saveModel(EIF_fit, path="./Models/EIF_fit")
h2o.shutdown(prompt = FALSE)
fwrite(x = dts_warn, file = output_file_csv, sep = ",", showProgress = TRUE, compress = "none")


# library(DescTools)
# table(dts_warn$W1_S4)                       # Examine distribution of categories
# SpearmanRho(dts_warn$W6_S3, dts_warn$W1_S4, conf.level = 0.95)  # Agreement with prior rule
# cor.test(dts_warn$W6_S3, dts_warn$W1_S4)    # Sensitivity analysis (rank vs. Pearson)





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
library(h2o)         #
library(ggplot2)
library(dplyr)

setwd(this.dir())

# ---------------------------------------------------------------------
# 2. Data import (reload saved objects)
# ---------------------------------------------------------------------
input_file_rdata <- "./Data/Step6_ML_outlier_detection.Rdata"
load(file = input_file_rdata)

(tbl <- table(dts_warn$W1_S4))
prop.table(tbl)*1000


# ---------------------------------------------------------------------
# 3. Data visualization (scores distribution)
# ---------------------------------------------------------------------
vert_lines <- data.frame(
  thr = c(0.35, 0.4, 0.45),
  col = c("red", "darkgreen", "purple")
)
p1 <- ggplot(dts_score, aes(x = anomaly_score)) +
  geom_histogram(fill = "navy", color = "white", bins=30) +
  scale_x_continuous(limits=c(0.29,0.5), breaks=c(0.3, 0.35, 0.4, 0.45, 0.5)) +
  scale_y_continuous(trans=scales::log1p_trans(), labels = scales::label_log(signed=F),
                     breaks=10^(0:6)) +
  geom_vline(data = vert_lines,
             aes(xintercept = thr, color = col),
             linetype = "dashed", alpha=0.6,
             linewidth = 1.1, show.legend=F) +
  labs(
    x = "Anomaly score",
    y = "Absolute frequency (n)",
    title = "Extended Isolation Forest"
    ) +
  theme_bw()

dev.new()
plot(p1)

tiff(file="./Figures/EIF_hist_anomalyScore.tiff", compress="zip", 
     width=4000, height=3000, res=600)
plot(p1)
dev.off()

# Quick diagnostics
table(dts_warn$W1_S4)
prop.table(table(dts_warn$W1_S4))
