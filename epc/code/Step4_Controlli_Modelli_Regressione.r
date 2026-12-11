# =====================================================================
# 4. Regression-based diagnostics
# =====================================================================
rm(list = ls())
graphics.off()

# ---------------------------------------------------------------------
# Load required libraries
# ---------------------------------------------------------------------
library(this.path)
library(bit64)
library(data.table)
library(fst)
library(ggplot2)
library(dplyr)

# ---------------------------------------------------------------------
# Set working directory
# ---------------------------------------------------------------------
setwd(this.dir())
source("Additional_Functions.r")  

# ---------------------------------------------------------------------
# Define input and output file paths
# ---------------------------------------------------------------------
input_file_fst  <- "./Data/Step3_bivariate_diagnostics.fst"
output_file_fst <- "./Data/Step4_regression_diagnostics.fst"
output_file_rdata <- "./Data/Step4_regression_diagnostics.Rdata"
output_file_csv <- "./Data/Step4_regression_diagnostics.csv"

# =====================================================================
# 1. Data import
# =====================================================================
if (file.exists(input_file_fst)) {
  message("Loading data from .fst file")
  dts <- read_fst(input_file_fst, as.data.table = FALSE)
} else {
  stop("The .fst file was not found: ", input_file_fst)
}
# Work copy for bivariate diagnostics
dts_warn <- dts


# =====================================================================
# 2. Create subgroups defined by energy vectors
# =====================================================================
vett_energ_vars <- c(
  "ci_vettore_energetico_1", "ci_vettore_energetico_2",
  "ce_vettore_energetico_1", "pa_vettore_energetico",
  "pfr_vettore_energetico_1", "pfr_vettore_energetico_2"
)
map_vettori <- data.frame(
  orig = c("", "Biomasse liquide e gassose","Biomasse solide","Carbone","Energia elettrica",
           "Gas naturale","Gasolio e olio combustibile","GPL","Olio combustibile",
           "RSU per teleriscaldamento","Solare termico","Teleriscaldamento"),
  code = c("N", "BIOLG","BIOSO","CARB","ELE","GAS","GOIL","GPL","OIL","TELRSU","SOL","TEL"),
  stringsAsFactors = FALSE
)
recode_vec <- function(x, map_df) {
  z   <- as.character(trimws(x))
  z[is.na(z)] <- ""
  idx <- match(z, map_df$orig)
  map_df$code[idx]
}
dts_warn <- dts_warn %>%
  mutate(across(all_of(vett_energ_vars),
                ~ recode_vec(., map_vettori),
                .names = "{.col}_tmp")) %>%
  arrange(across(ends_with("_tmp"))) %>%
  mutate(group_label = do.call(paste, c(across(ends_with("_tmp")), sep = "_")) ) %>%
  group_by(group_label) %>%
  ungroup() %>%
  select(-ends_with("_tmp"))

# sort(table(dts_warn$group_label))


# --------------------------------------
# Descriptive statistics for subgroups
# --------------------------------------
# Frequency of each subgroup
# sort(table(dts_warn$gruppiVE))

# Identify "large" subgroups to be eligible for regression modeling
tbl_grVE  <- table(dts_warn$group_label)
filt_grVE <- tbl_grVE > 2500
grVE      <- names(sort(-tbl_grVE[filt_grVE]))

# Extract one representative row per large subgroup to display composition
out <- dts_warn %>%
  filter(group_label %in% grVE) %>%
  group_by(group_label) %>%
  summarise(
    N = n(),
    across(all_of(vett_energ_vars), ~ first(.)),
    .groups = "drop"
  ) %>%
  arrange(desc(N)) %>% as.data.frame()

# print(out)
 out %>% as.data.frame() %>% arrange(-N) %>% filter(N>7000) %>% 
         gt::gt() %>% gt::as_rtf() %>% writeLines("./Docs/Table1.rtf")


# =====================================================================
# 3. Regression-based diagnostics
# =====================================================================

# ---------------------------------------------------------------------
# Define thresholds for residual-based penalties
# ---------------------------------------------------------------------
soglie  <- c(2.5, 5)
penalties <- c(1, 2)

# ---------------------------------------------------------------------
# 3.1 Subgroups with GAS energy-vector only
# ---------------------------------------------------------------------
# Keep records belonging to the selected energy-vector subgroups
# and exclude cases with zero natural gas consumption
idx_sel <- grepl("^(GAS|N)(_?(GAS|N))*$", out$group_label) & !grepl("^N(_N)*$", out$group_label)
sel_groups1 <- out[idx_sel, "group_label"]

subdts <- dts_warn %>%
  filter((group_label %in% sel_groups1) & cons_GasNatur != 0) %>%
  mutate(
    l10_consGasNatur = log10(cons_GasNatur),
    l10_SupUtileRisc = log10(1 + SupUtileRisc),
    l10_ep_gl_nren   = log10(1 + ep_gl_nren)
  ) %>%
  select(cod_ape, contains("l10_")) %>%
  na.omit()

# Fit linear regression model on log-transformed scale
lm_fit1 <- lm(l10_consGasNatur ~ l10_SupUtileRisc + l10_ep_gl_nren, data = subdts)
# plot(lm_fit1)  # optional diagnostic plots

# Compute residuals, relative errors, and penalty scores
subdts <- subdts %>%
  mutate(
    resid    = resid(lm_fit1),
    err_pct  = 100 * abs(resid / l10_consGasNatur),
    tmp_warn = step4_warn_resid_errpct(err_pct, thresholds = soglie, penalty = penalties)
  )

# Merge penalties back to the main dataset
dts_warn <- dts_warn %>%
  left_join(subdts %>% select(cod_ape, tmp_warn), by = "cod_ape") %>%
  mutate(W1_S3 = ifelse(is.na(tmp_warn), 0, tmp_warn)) %>%
  select(-tmp_warn)

# Post-check summary tables
# summary(lm_fit1)
# table(subdts$tmp_warn)
# prop.table(table(subdts$tmp_warn))
# table(subdts$tmp_warn) %>% as.data.frame() %>% rename(W1_S3 = Var1) %>% gt::gt()


# ---------------------------------------------------------------------
# 3.2 Subgroup "All-electric systems"
# ---------------------------------------------------------------------
# Keep records belonging to the all-electric subgroup,
# where electricity is the sole energy vector for space heating,
# cooling, domestic hot water production, and renewable-based systems (PFR)
idx_sel <- grepl("^(ELE|N)(_?(ELE|N))*$", out$group_label) & !grepl("^N(_N)*$", out$group_label)
sel_groups2 <- out[idx_sel, "group_label"]

subdts <- dts_warn %>%
  filter((group_label %in% sel_groups2) & cons_EnergElettr > 0) %>%
  mutate(
    l10_cons_EnergElettr = log10(cons_EnergElettr),
    l10_SupUtileRisc     = log10(1 + SupUtileRisc),
    l10_ep_gl_nren       = log10(1 + ep_gl_nren)
  ) %>%
  select(cod_ape, contains("l10_")) %>%
  na.omit()

# Fit linear regression model on log-transformed scale
lm_fit2 <- lm(l10_cons_EnergElettr ~ l10_SupUtileRisc + l10_ep_gl_nren, data = subdts)

# Compute residuals, relative errors, and penalty scores
subdts <- subdts %>%
  mutate(
    resid    = resid(lm_fit2),
    err_pct  = 100 * abs(resid / l10_cons_EnergElettr),
    tmp_warn = step4_warn_resid_errpct(err_pct, thresholds = soglie, penalty = penalties)
  )

# Merge penalties back to the main dataset
dts_warn <- dts_warn %>%
  left_join(subdts %>% select(cod_ape, tmp_warn), by = "cod_ape") %>%
  mutate(W2_S3 = ifelse(is.na(tmp_warn), 0, tmp_warn)) %>%
  select(-tmp_warn)

# Post-check summary tables
# summary(lm_fit2)
# table(subdts$tmp_warn)
# prop.table(table(subdts$tmp_warn))
# table(subdts$tmp_warn) %>% as.data.frame() %>% rename(W2_S3 = Var1) %>% gt::gt()
# dts_warn %>% filter(W2_S3>0 & (group_label %in% sel_groups)) %>% 
#              select(group_label, W2_S3) %>% 
#              group_by(W2_S3, group_label) %>%
#              summarize(N=n()) %>%  as.data.frame()



# ---------------------------------------------------------------------
# 3.3 Subgroup "GAS_N_ELE_GAS_N_N"
# ---------------------------------------------------------------------
# Gas is the energy vector for space heating (ci) and domestic hot water (pa);
# electricity is the energy vector for cooling (ce). Other vectors are absent.
sel_groups3 <- "GAS_N_ELE_GAS_N_N"

# Keep records in the selected configuration and exclude zero gas consumption
subdts <- dts_warn %>%
  filter((group_label == sel_groups3) & cons_GasNatur > 0) %>%
  mutate(
    l10_cons_GasNatur = log10(1 + cons_GasNatur),
    l10_SupUtileRisc  = log10(1 + SupUtileRisc),
    l10_ci_epnren     = log10(1 + ci_epnren),
    l10_pa_epnren     = log10(1 + pa_epnren)
  ) %>%
  select(cod_ape, contains("l10_")) %>%
  na.omit()

# Fit linear regression model on the log(1+x) scale
# Response: natural gas consumption
# Predictors: heated surface, ci_epnren (heating), pa_epnren (DHW)
lm_fit3 <- lm(l10_cons_GasNatur ~ l10_SupUtileRisc + l10_ci_epnren + l10_pa_epnren, data = subdts)

# Compute residuals, relative error (%), and assign penalties
subdts <- subdts %>%
  mutate(
    resid    = resid(lm_fit3),
    err_pct  = 100 * abs(resid / l10_cons_GasNatur),
    tmp_warn = step4_warn_resid_errpct(err_pct, thresholds = soglie, penalty=penalties)
  )

# Merge penalties back to the full dataset; non-modeled records get 0
dts_warn <- dts_warn %>%
  left_join(subdts %>% select(cod_ape, tmp_warn), by = "cod_ape") %>%
  mutate(W3_S3 = ifelse(is.na(tmp_warn), 0, tmp_warn)) %>%
  select(-tmp_warn)

# Post-check summary tables
# summary(lm_fit3) 
# table(subdts$tmp_warn)
# prop.table(table(subdts$tmp_warn))
# table(subdts$tmp_warn) %>% as.data.frame() %>% rename(W3_S3 = Var1) %>% gt::gt()


# ---------------------------------------------------------------------
# 3.4 Subgroup "GAS_N_N_ELE_N_N"
# ---------------------------------------------------------------------
# Gas is the energy vector for space heating (ci) and
# electricity is the energy vector for domestic hot water (pa)
# Other vectors are absent (N).
sel_groups4 <- "GAS_N_N_ELE_N_N"
 
subdts <- dts_warn %>% filter((group_label == sel_groups4) & cons_GasNatur>0) %>%
          mutate(l10_cons_GasNatur = log10(1+cons_GasNatur),
                 l10_SupUtileRisc  = log10(1+SupUtileRisc),
                 l10_ci_epnren     = log10(1+ci_epnren)) %>%
          select(cod_ape, contains("l10_")) %>%
          na.omit()
lm_fit4 <- lm(l10_cons_GasNatur ~ l10_SupUtileRisc + l10_ci_epnren, data=subdts)

# Compute residuals, relative error (%), and assign penalties
subdts <- subdts %>%
          mutate(resid = resid(lm_fit4),
                 err_pct = 100*abs(resid/l10_cons_GasNatur),
                 tmp_warn = step4_warn_resid_errpct(err_pct, thresholds=soglie, penalty=penalties) )

# Merge penalties back to the full dataset; non-modeled records get 0
dts_warn <- dts_warn %>%
            left_join(subdts %>% select(cod_ape, tmp_warn), by="cod_ape") %>%
            mutate(W4_S3 = ifelse(is.na(tmp_warn), 0, tmp_warn)) %>%
            select(-tmp_warn)

# Post-check summary tables
# summary(lm_fit4)
# table(subdts$tmp_warn)
# prop.table(table(subdts$tmp_warn))
# table(subdts$tmp_warn) %>% as.data.frame() %>% rename(W4_S3 = Var1) %>% gt::gt()


# ---------------------------------------------------------------------
# 3.5 Subgroup "GAS_N_N_GAS_SOL_N"
# ---------------------------------------------------------------------
# Gas is the energy vector for space heating (ci) and domestic hot water (pa);
# solar for PFR
# Other vectors are absent (N).
sel_groups5 <- "GAS_N_N_GAS_SOL_N"
 
subdts <- dts_warn %>% filter((group_label == sel_groups5) & cons_GasNatur>0) %>%
          mutate(l10_cons_GasNatur=log10(1+cons_GasNatur),
                 l10_SupUtileRisc=log10(1+SupUtileRisc),
                 l10_ep_gl_nren=log10(1+ep_gl_nren)) %>%
          select(cod_ape, contains("l10_")) %>%
          na.omit()
lm_fit5 <- lm(l10_cons_GasNatur ~ l10_SupUtileRisc+l10_ep_gl_nren, data=subdts)

# Compute residuals, relative error (%), and assign penalties
subdts <- subdts %>%
          mutate(resid = resid(lm_fit5),
                 err_pct = 100*abs(resid/l10_cons_GasNatur),
                 tmp_warn = step4_warn_resid_errpct(err_pct, thresholds=soglie, penalty=penalties) )

# Merge penalties back to the full dataset; non-modeled records get 0
dts_warn <- dts_warn %>%
            left_join(subdts %>% select(cod_ape, tmp_warn), by="cod_ape") %>%
            mutate(W5_S3 = ifelse(is.na(tmp_warn), 0, tmp_warn)) %>%
            select(-tmp_warn)

# Post-check summary tables
# summary(lm_fit5)
# table(subdts$tmp_warn)
# prop.table(table(subdts$tmp_warn))
# table(subdts$tmp_warn) %>% as.data.frame() %>% rename(W5_S3 = Var1) %>% gt::gt()



# ---------------------------------------------------------------------
# 3. Export 
# ---------------------------------------------------------------------
write_fst(dts_warn, output_file_fst, compress = 50)
save(dts_warn, file=output_file_rdata)
fwrite(x = dts_warn, file = output_file_csv, sep = ",", showProgress = TRUE, compress = "none")


#######################
# Grafici descrittivi
#######################
df <- dts_warn %>% 
      filter(group_label %in% c(sel_groups1, sel_groups2, sel_groups3, sel_groups4, sel_groups5)) %>%
      mutate(Wtot_S3=W1_S3+W2_S3+W3_S3+W4_S3+W5_S3) %>%
      count(Wtot_S3, name="Count") %>% 
      mutate(Percentage=round(100*Count/sum(Count),1)) 
df %>% gt::gt()
ggplot(df, aes(x=factor(Wtot_S3), y=Percentage)) + 
  geom_col(width = 0.8, fill="#00BFFF") +
  labs(x="Wtot_S3") +
  theme_bw()

tmp <- dts_warn %>% 
       filter(group_label %in% c(sel_groups1, sel_groups2, sel_groups3, sel_groups4, sel_groups5))  
dim(tmp)[1]/dim(dts_warn)[1]

# table(subdts$tmp_warn)
# prop.table(table(subdts$tmp_warn))

