# =====================================================================
# Final dataset (Step 8): step scores Wtot_S1-Wtot_S4, overall score
# Wtot and other aggregates. The two XGBoost models (W1_S4, W2_S4) are
# counted in Step 3; Step 4 includes only EIF (W3_S4) and the
# autoencoder (W4_S4).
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


# ---------------------------------------------------------------------
# Define input and output file paths
# ---------------------------------------------------------------------
input_file_fst <- "./Data/Step7_ML_outlier_detection.fst"      
output_file    <- "./Data/Final_dataset_with_Wvariables.Rdata" 
output_file_csv    <- "./Data/Final_dataset_with_Wvariables.csv" 
  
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

# ---------------------------------------------------------------------
# Step aggregates
# The two XGBoost models of Step 5 (W1_S4, W2_S4) are regression-based
# reference models and are counted in Step 3, with the five regressions;
# Step 4 counts only EIF (W3_S4) and autoencoder (W4_S4). The column
# names keep the suffix _S4. Missing values (EPCs not scored by the EIF
# or by the autoencoder) count as 0.
# ---------------------------------------------------------------------
# Working copy for downstream diagnostics and warnings
# - Keep original 'dts' intact; mutate 'dts_warn' with scores/flags only.
# Wtot_S1 includes the S1 checks with a letter (W4a_S1 ... W8g_S1); the
# software anomalies W20_S2-W24_S2 are in Wtot_S2; the recurrences W30_S2
# and W31_S2 are outside Wtot_S2. Weights are 1 for every check. In the
# other aggregates, the S1 checks with statistical fences (s1_stat()) are
# all the S1 checks except W6_S1, W7_S1 and W10_S1, which are rules.
# Utility: sum of the S1 checks with statistical fences
s1_stat <- function(x) rowSums(select(x, matches("^W[0-9]+[a-z]?_S1$"), -W6_S1, -W7_S1, -W10_S1), na.rm = TRUE)
dts_warn <- dts %>%
            mutate(Wtot_S1 = rowSums(select(., matches("^W[0-9]+[a-z]?_S1$")), na.rm = TRUE)) %>%
            mutate(Wtot_S2 = rowSums(select(., matches("^W[0-9]+_S2$"), -W30_S2, -W31_S2), na.rm = TRUE)) %>%
            mutate(Wtot_S3 = rowSums(select(., matches("^W[0-9]+_S3$"), W1_S4, W2_S4), na.rm = TRUE)) %>%
            mutate(Wtot_S4 = rowSums(select(., W3_S4, W4_S4), na.rm = TRUE)) %>%
            mutate(Wtot_Uni   = s1_stat(.) + W7_S1 + W10_S1) %>%
            mutate(Wtot_Multi = W6_S1 + Wtot_S2 + Wtot_S3 + Wtot_S4) %>%
            mutate(Wtot_Deduc = W6_S1 + W7_S1 + W10_S1 + Wtot_S2) %>%
            mutate(Wtot_Infer = s1_stat(.) + Wtot_S3 + Wtot_S4) %>%
            mutate(Wtot_Sup   = W6_S1 + W7_S1 + W10_S1 + Wtot_S2 + Wtot_S3) %>%
            mutate(Wtot_Unsup = s1_stat(.) + Wtot_S4) %>%
            mutate(Wtot = Wtot_S1 + Wtot_S2 + Wtot_S3 + Wtot_S4 )

save(dts_warn, file=output_file)	
fwrite(x = dts_warn, file = output_file_csv, sep = ",", showProgress = TRUE, compress = "none")
		

# Upper limit of the y axis taken from the data.
p1 <- ggplot(dts_warn, aes(x = factor(Wtot))) +
  geom_bar(fill = "navy", color = "white") +
  scale_y_continuous(labels = scales::label_comma(), breaks = scales::breaks_width(100000), limits = c(0, NA)) +
  labs(x="Overall score", y="Absolute frequency") +
  scale_color_identity() +  
  theme_bw()

dev.new()
plot(p1)

tiff(file = "./Figures/Overall_score_hist.tiff",
     compress = "zip", width = 5000, height = 3000, res = 600)
plot(p1)
dev.off()


# Upper limit of the y axis taken from the data, as in p1.
p2 <- ggplot(dts_warn, aes(x = factor(Wtot))) +
  geom_bar(fill = "navy", color = "white") +
  scale_y_continuous(trans=scales::log1p_trans(), labels = scales::label_log(signed=F),
                     breaks=10^(0:6), limits=c(0,NA)) +
  labs(x="Overall score", y="Absolute frequency") +
  scale_color_identity() +  
  theme_bw()

dev.new()
plot(p2)

tiff(file = "./Figures/Overall_score_hist_log.tiff",
     compress = "zip", width = 5000, height = 3000, res = 600)
plot(p2)
dev.off()

# Quick diagnostics
table(dts_warn$Wtot)
prop.table(table(dts_warn$Wtot))



