# =====================================================================
# Univariate diagnostics
# Checks of the S1 family (functions in Additional_Functions.r):
# - Tukey fences of W2_S1, W4 and W5 computed within nine
#   plant-configuration groups; the plants simulated for undersizing are
#   read with their real generator (step1_groups_undersized());
# - data of simulated plants out of the fences, with no points
#   (sim_services());
# - W2_S1 on consumption per m2 of heated surface;
# - W3_S1: one signal per fact (size, height, S/V, A_sol, cooled share);
# - W4_S1 divided by service (W4a-W4k_S1), with one signal per fact; DHW
#   EP in the dedicated check W4b_S1; W4l_S1, factor between the global
#   non-renewable EP and the consumptions: no points below a deviation of
#   0.1% and before CENED+2 version 1.1.6 (17/10/2016), case recorded in
#   W24_S2;
# - W5_S1 divided by service (W5a-W5c_S1), rules by generator; the code
#   999.99 of sw_code_eff() out of the fences, recorded in W21_S2;
# - W6_S1 one point per EPC;
# - W8_S1: nominal power, divided by service (W8a-W8g_S1);
# - W9_S1: CO2 emissions, without the low side when biomass is present;
# - W10_S1: Y_IE equal to zero from 15/01/2016.
# Weights are 1 for every check. Per-variable columns are kept (W2_S1_*,
# W3_S1_*, W4_S1_*, W5_S1_*, W6_S1_*). NT_<check>: number of active
# elementary tests of each check, for N(x); the checks run with encoded
# penalties (section 3).
# =====================================================================
rm(list = ls())
graphics.off()

# ---------------------------------------------------------------------
# Load required libraries
# ---------------------------------------------------------------------
library(this.path)
library(readstata13)
library(bit64)
library(data.table)
library(ggplot2)
library(fst)
library(dplyr)

# ---------------------------------------------------------------------
# Set working directory
# ---------------------------------------------------------------------
setwd(this.dir())
source("Additional_Functions.r")

# ---------------------------------------------------------------------
# Define input and output file paths
# ---------------------------------------------------------------------
input_file_fst <- "./Data/Step1_data_clean.fst"
input_file_csv <- "./Data/Step1_data_clean.csv"
output_file_fst <- "./Data/Step2_univariate_diagnostics.fst"
output_file_csv <- "./Data/Step2_univariate_diagnostics.csv"

# ---------------------------------------------------------------------
# Options
# ---------------------------------------------------------------------
sv_rule        <- "statistical"   # W3_S1, S/V: "statistical" (default) or "valle_aosta"
w8_boiler_rule <- "statistical"   # W8a/W8b_S1, boilers of autonomous plants: "statistical" (default) or "region"

# Encoded penalties, to count the elementary tests at the end of the
# checks: the checks run with pen_enc, the points use pen_points.
pen_points <- c(1, 2)      # penalties of the checks: moderate 1, severe 2
pen_enc    <- c(1, 1000)   # encoded penalties: moderate 1, severe 1000

# =====================================================================
# 1. Data Import
# =====================================================================
# Load the cleaned dataset from .fst if present; otherwise import from .csv and cache to .fst
if (file.exists(input_file_fst)) {
  message("Loading data from .fst file")
  dts <- read_fst(input_file_fst, as.data.table = FALSE)
} else {
  message("The .fst file was not found: importing from .csv and saving as .fst")
  dts <- fread(input_file_csv, sep = ",", showProgress = TRUE, nThread = 12)
  write_fst(dts, input_file_fst, compress = 50)
}
cat(sprintf("Number of observations in the original dataset: %s\n", nrow(dts)))
var_names <- names(dts)

# =====================================================================
# 1b. Plant-configuration groups
# =====================================================================
# Rule of W20_S2 (sw_empty_cons()): heating or DHW simulated
# (heating_simulated(), dhw_simulated()) from CENED+2 version 1.1.12,
# which leaves some consumption items empty. These items get no penalty
# in W2_S1; W20_S2 (Step 3) records the EPCs.
dts$simulato_sw <- sw_empty_cons(dts)

# Nine groups defined by rules on the plant types; plants simulated for
# undersizing read with their real generator (step1_groups_undersized()).
dts$gruppo_impianti <- step1_groups_undersized(dts)
cat(sprintf("Plant groups: %s\n", length(unique(dts$gruppo_impianti))))
# sort(table(dts$gruppo_impianti), decreasing = TRUE)

# Services computed by the software for a simulated plant (absent or
# undersized): their data do not enter the fences and get no points in
# the S1 checks.
dts <- dts %>% bind_cols(sim_services(dts) %>% rename(sim_risc = risc, sim_acs = acs, sim_raff = raff))
# colSums(dts[, c("sim_risc", "sim_acs", "sim_raff")])

# =====================================================================
# 2. Univariate checks by domain
# =====================================================================

# ---------------------------------------------------------------------
# 2.1 Number of building units: sanity checks
# ---------------------------------------------------------------------
k <- c(1.5, 3)
penalty <- pen_enc
dts_warn <- dts %>%
  mutate(W1_S1  = step1_warn_num_unit_imm(numero_unita_immobiliari, k, penalty)) %>%
  as.data.frame()
# Diagnostics examples:
# table(dts_warn$W1_S1)
# barplot(table(dts_warn$W1_S1))
# dts_warn %>% count(W1_S1, name = "Count") %>% mutate(Percentage = round(100*Count/sum(Count), 1)) %>% gt::gt()

# ---------------------------------------------------------------------
# 2.2 Energy consumption (all 'cons_' variables): sanity checks
# Outliers on log10(consumption / heated surface), with Tukey fences
# within plant groups; missing items are not penalized for the EPCs of
# sw_empty_cons(), recorded in W20_S2. Consumption of simulated services
# out of the fences, with no points and no penalty for the missing item
# (sim_item(): natural gas when heating or DHW is simulated, grid
# electricity when cooling is simulated).
# ---------------------------------------------------------------------
cons_vars <- var_names[grepl("^cons_", var_names)]
k <- c(1.5, 3)
penalty <- pen_enc

dts_warn <- dts_warn %>%
  mutate(
    across(
      all_of(cons_vars),
      \(x) step1_warn_consumo_grp(replace(x, sim_item(dts_warn, cur_column()), NA),
                                  area = SupUtileRisc, group = gruppo_impianti,
                                  absent = simulato_sw | sim_item(dts_warn, cur_column()),
                                  k_tukey = k, penalty = penalty),
      .names = "W2_S1_{.col}"
    ),
    W2_S1 = rowSums(across(all_of(paste0("W2_S1_", cons_vars))))
  ) %>%
  as.data.frame()
# Side of the signals on grid electricity and natural gas, used by the
# one-signal rules of the W4 family and of W9_S1.
w2_items <- c(cons_EnergElettr = "cons_EnergElettr", cons_GasNatur = "cons_GasNatur")
w2_side <- lapply(w2_items, function(v) {
  x <- replace(num_val(dts_warn[[v]]), sim_item(dts_warn, v), NA) / num_val(dts_warn$SupUtileRisc)
  x[!is.finite(x)] <- NA
  return(tukey_side_grp(my_log10(x), dts_warn[[paste0("W2_S1_", v)]] > 0, dts_warn$gruppo_impianti))
})
w2_pts <- list(cons_EnergElettr = dts_warn$W2_S1_cons_EnergElettr, cons_GasNatur = dts_warn$W2_S1_cons_GasNatur)
# Diagnostics examples:
# table(dts_warn$W2_S1, useNA = "always")
# dts_warn %>% count(W2_S1, name = "Count") %>% mutate(Percentage = round(100*Count/sum(Count), 1)) %>% gt::gt()

# ---------------------------------------------------------------------
# 2.3 Building surfaces and volumes: sanity checks
# One signal per fact: size within the type of object (step1_warn_size());
# height, the higher score between the heated part and the cooled part
# when it differs (step1_warn_height(), fences within AnnoCostruzione);
# S/V with the option sv_rule (step1_warn_sv()); A_sol with fixed
# thresholds and its own point for zero (step1_warn_asol()); cooled share
# (step1_warn_cooled_share()). The dispersing surface is in S/V. Missing
# values penalty[1], negative values penalty[2].
# ---------------------------------------------------------------------
k <- c(1.5, 3)
penalty <- pen_enc

# Test snippet:
# warn <- step1_warn_size(dts$SupUtileRisc, dts$numero_unita_immobiliari, dts$intero_edificio,
#                         dts$gruppo_unita_immobiliari)
# table(warn)

dts_warn <- dts_warn %>%
  mutate(
    W3_S1_dimensione            = step1_warn_size(SupUtileRisc, numero_unita_immobiliari, intero_edificio,
                                                  gruppo_unita_immobiliari, penalty = penalty),
    W3_S1_altezza               = step1_warn_height(VolLordoRisc, SupUtileRisc, VolLordoRaff, SupUtileRaff,
                                                    AnnoCostruzione, k_tukey = k, penalty = penalty),
    W3_S1_rapporto_sv           = step1_warn_sv(rapporto_sv, rule = sv_rule, k_tukey = k, penalty = penalty),
    W3_S1_a_sol_est_a_sup_utile = step1_warn_asol(a_sol_est_a_sup_utile, penalty = penalty),
    W3_S1_quota_raffrescata     = step1_warn_cooled_share(SupUtileRaff, SupUtileRisc, k_tukey = k, penalty = penalty),
    W3_S1 = W3_S1_dimensione + W3_S1_altezza + W3_S1_rapporto_sv + W3_S1_a_sol_est_a_sup_utile +
            W3_S1_quota_raffrescata
  ) %>%
  as.data.frame()
# Diagnostics examples:
# table(dts_warn$W3_S1, useNA = "always")
# dts_warn %>% count(W3_S1, name = "Count") %>% mutate(Percentage = round(100*Count/sum(Count), 1)) %>% gt::gt()

# ---------------------------------------------------------------------
# 2.4 Energy performance indices and exported energy: sanity checks
# Tukey fences within plant groups. W4_S1 divided by service
# (step1_w4_map()): W4a_S1 heating, W4c_S1 cooling, W4d_S1 ventilation,
# W4e_S1 lighting, W4f_S1 transport, W4h_S1 global EP, W4i_S1 exported
# energy, W4j_S1 reachable EP of the interventions, W4k_S1 EP «se nuovo»;
# DHW EP in W4b_S1 (section 2.5b); columns ic and pfr left out. Simulated
# data out of the fences (sim_item()); one signal per fact
# (step1_w4_one_signal()); W4a_S1 also counts a heating need EPH,nd above
# 1,500 kWh/m2 (step1_warn_eph_nd()). CO2 = W9_S1 (step1_warn_co2()).
# W4l_S1, factor between the global non-renewable EP and the consumptions
# (step1_warn_factor()): the EPCs flagged by W7_S2 get no points (one
# fact, one signal), with W7_S2 computed here by the function of Step 3.
# Before CENED+2 version 1.1.6 (17/10/2016) EP and consumptions are a
# software anomaly: W4l_S1 gives no points and W24_S2 records the case
# (sw_factor_cons()).
# ---------------------------------------------------------------------
prest_energ_vars <- var_names[grepl("ren", var_names)][-c(5, 7, 9, 11, 13, 15, 17)]
prest_energ_vars <- c("energia_esportata", prest_energ_vars)
w4_map  <- step1_w4_map(prest_energ_vars)
w4_vars <- names(w4_map)[!is.na(w4_map) & w4_map != "W4b_S1"]
k <- c(1.5, 3)
penalty <- pen_enc

dts_warn <- dts_warn %>%
  mutate(
    across(
      all_of(w4_vars),
      \(x) step1_warn_prest_energ_grp(replace(num_val(x), sim_item(dts_warn, cur_column()), NA),
                                      group = gruppo_impianti, k_tukey = k, penalty = penalty),
      .names = "W4_S1_{.col}"
    )
  ) %>%
  as.data.frame()

# One signal per fact (global EP, 24.1% rule, same number as a consumption of W2_S1, set of interventions)
w4 <- step1_w4_one_signal(dts_warn, dts_warn[, paste0("W4_S1_", w4_vars)], group = dts_warn$gruppo_impianti,
                          w2_pts = w2_pts, w2_side = w2_side)
dts_warn[, paste0("W4_S1_", w4_vars)] <- w4$pts
dts_warn$W4_S1_ep_h_nd <- step1_warn_eph_nd(dts_warn$ep_h_nd, penalty = penalty)
for (w in sort(unique(w4_map[w4_vars]))) {
  vv <- paste0("W4_S1_", c(w4_vars[w4_map[w4_vars] == w], if (w == "W4a_S1") "ep_h_nd"))
  dts_warn[[w]] <- rowSums(dts_warn[, vv, drop = FALSE])
}
# W9_S1: CO2
dts_warn$W9_S1 <- step1_warn_co2(dts_warn, group = dts_warn$gruppo_impianti, w2_pts = w2_pts, w2_side = w2_side,
                                 w4 = w4, k_tukey = k, penalty = penalty)
# W4l_S1: factor between the global non-renewable EP and the consumptions
vett_energ_vars <- names(dts_warn)[grepl("_vettore_energetico", names(dts_warn))]
w7_chain <- step2_warn_carrier_cons_chain(dts_warn, vett_energ_vars)
w4l <- step1_warn_factor(dts_warn, group = dts_warn$gruppo_impianti, excl = w7_chain > 0,
                         k_tukey = k, penalty = penalty)
# Before CENED+2 version 1.1.6 no points: the case is recorded in W24_S2 (Step 3, section 2.13)
sw_w4l <- sw_factor_cons(dts_warn)
dts_warn$W4l_S1 <- ifelse(sw_w4l, 0L, w4l)
dts_warn$W24_S2 <- as.integer(sw_w4l & w4l > 0)
rm(w7_chain, w4l, sw_w4l)
# Diagnostics examples:
# sapply(dts_warn[, c(sort(unique(w4_map[w4_vars])), "W9_S1")], function(x) sum(x > 0))
# dts_warn %>% count(W4h_S1, name = "Count") %>% mutate(Percentage = round(100*Count/sum(Count), 1)) %>% gt::gt()

# ---------------------------------------------------------------------
# 2.5 Seasonal average system efficiency (heating, DHW, cooling): sanity checks
# Tukey fences within plant groups. The value 999.99 of sw_code_eff()
# (non-renewable energy of the service 0, from CENED+2 version 1.1.11) is
# removed from the fences with no penalty and recorded in W21_S2 (Step 3);
# values above one million are treated as values. W5_S1 divided by
# service (step1_warn_eff_service()): W5a_S1 heating, W5b_S1 DHW, W5c_S1
# cooling; the other seven columns are left out (always empty or almost
# always zero). Simulated values and the DHW code 0.51 out of the fences;
# rules by generator (DHW combustion generators: low limit 0.07).
# ---------------------------------------------------------------------
eff_serv <- c(ci_efficienza_media = "risc", pa_efficienza_media = "acs", ce_efficienza_media = "raff")
k <- c(1.5, 3)
penalty <- pen_enc

dts_warn <- dts_warn %>%
  mutate(
    across(
      all_of(names(eff_serv)),
      \(x) step1_warn_eff_service(dts_warn, eff_serv[[cur_column()]], group = gruppo_impianti,
                                  k_tukey = k, penalty = penalty),
      .names = "W5_S1_{.col}"
    ),
    W5a_S1 = W5_S1_ci_efficienza_media,
    W5b_S1 = W5_S1_pa_efficienza_media,
    W5c_S1 = W5_S1_ce_efficienza_media
  ) %>%
  as.data.frame()
# Diagnostics examples:
# table(dts_warn$W5b_S1, useNA = "always")
# dts_warn %>% count(W5a_S1, name = "Count") %>% mutate(Percentage = round(100*Count/sum(Count), 1)) %>% gt::gt()

# ---------------------------------------------------------------------
# 2.5b W4b_S1: dedicated check on the renewable EP of DHW
# step1_warn_dhw_ren(), after W5b_S1: a high auxiliary EP is not counted
# when the DHW efficiency is flagged low or, in boilers, is below 0.10
# (dhw_eff_low()); solar contribution equal to zero, 1 point only with
# solar thermal consumption (without consumption the zero is in W7_S2).
# ---------------------------------------------------------------------
k <- c(1.5, 3)
penalty <- pen_enc
eff_low_dhw <- dhw_eff_low(dts_warn, dts_warn$W5_S1_pa_efficienza_media, group = dts_warn$gruppo_impianti,
                           k_tukey = k, penalty = penalty)
dts_warn$W4b_S1 <- step1_warn_dhw_ren(dts_warn, eff_low = eff_low_dhw, prov = prov_istat(dts_warn$cod_ape),
                                      k_tukey = k, penalty = penalty)
# table(dts_warn$W4b_S1)

# ---------------------------------------------------------------------
# 2.6 Installation year (heating, cooling, domestic hot water, etc.)
# Perform a logical consistency check between the installation year of each system
# and the construction year of the building.
# Systems cannot be installed before the building itself was constructed.
# One point per EPC: the installation years compared with the same
# construction year are one fact. The construction year can be the year
# of a renovation made after the installation of the generator, so a
# signal is not always an error.
# ---------------------------------------------------------------------
anno_vars <- var_names[grepl("anno", var_names)][-1]

step6_warn_year <- function(data, year_var, build_year) {
  dts <- data %>%
    mutate(
      ACinf = case_when(
        !!sym(build_year) == "Before 1930" ~ -Inf,
        !!sym(build_year) == "1930-1945"   ~ 1930,
        !!sym(build_year) == "1946-1960"   ~ 1946,
        !!sym(build_year) == "1961-1976"   ~ 1961,
        !!sym(build_year) == "1977-1992"   ~ 1977,
        !!sym(build_year) == "1993-2006"   ~ 1993,
        !!sym(build_year) == "After 2006"  ~ 2006
      )
    )
  dts <- dts %>%
    mutate(warn = ifelse(year_var < ACinf - 1 & !is.na(year_var) & !is.na(ACinf), 1, 0))
  return(dts$warn)
}

# Test snippet:
# step6_warn_year(dts_warn, "ci_anno_installazione_1", "AnnoCostruzione")

dts_warn <- dts_warn %>%
  mutate(
    across(
      all_of(anno_vars),
      \(x) step6_warn_year(., x, "AnnoCostruzione"),
      .names = "W6_S1_{.col}"
    ),
    W6_S1 = as.integer(rowSums(across(starts_with("W6_S1_"))) > 0)
  )

# ---------------------------------------------------------------------
# 2.7 Year of construction: sanity checks
# Check for missing or implausible construction years (e.g., before 1400 or after 2025).
# ---------------------------------------------------------------------
dts_warn <- dts_warn %>%
  mutate(
    W7_S1 = ifelse(anno_costruzione == "" | anno_costruzione_num < 1400 | anno_costruzione_num > 2025, 1, 0),
    W7_S1 = ifelse(is.na(W7_S1), 0, W7_S1)
  )

# Diagnostics example:
# table(dts_warn$W7_S1, useNA = "always")

# ---------------------------------------------------------------------
# 2.8 W8_S1 — Nominal power of the generators
# step1_warn_power(), divided by service: W8a_S1 heating, W8b_S1 DHW,
# W8c_S1 cooling, W8d_S1 mechanical ventilation, W8g_S1 renewables. The
# coherence at 35 kW is recorded by W30_S2 (Step 3), outside Wtot (column
# w8_coer35).
# ---------------------------------------------------------------------
k <- c(1.5, 3)
penalty <- pen_enc
w8 <- step1_warn_power(dts_warn, group = dts_warn$gruppo_impianti, boiler_rule = w8_boiler_rule,
                       k_tukey = k, penalty = penalty)
dts_warn <- dts_warn %>%
  bind_cols(w8 %>% rename(W8a_S1 = risc, W8b_S1 = acs, W8c_S1 = raff, W8d_S1 = vm, W8g_S1 = rinn,
                          w8_coer35 = coer35))
# sapply(w8[, 1:5], function(x) c(EPC = sum(x > 0), points = sum(x)))

# ---------------------------------------------------------------------
# 2.9 W10_S1 — Periodic thermal transmittance equal to zero
# Y_IE equal to zero in the EPCs deposited from 15/01/2016
# (step1_warn_yie_zero()); earlier zeros in W23_S2.
# ---------------------------------------------------------------------
penalty <- pen_enc
dts_warn <- dts_warn %>%
  mutate(W10_S1 = step1_warn_yie_zero(y_ie, ins_date(dts_warn), penalty = penalty))
# table(dts_warn$W10_S1)

# =====================================================================
# 3. Data export after univariate diagnostics
# =====================================================================
# ---------------------------------------------------------------------
# Points and number of active tests. The checks above ran with pen_enc:
# in each column the units are the moderate signals and the thousands the
# severe ones. Points with pen_points (1 and 2); NT_<check> = active
# elementary tests of the check (moderate + severe), used for N(x)
# (n_tests() in Additional_Functions.r).
# ---------------------------------------------------------------------
for (v in grep("^W[0-9]+[a-z]?_S1(_.+)?$", names(dts_warn), value = TRUE)) {
  z  <- round(dts_warn[[v]])
  n1 <- z %% pen_enc[2]
  n2 <- z %/% pen_enc[2]
  stopifnot(all(is.na(z) | n1 < pen_enc[2] / 10))
  pts <- pen_points[1] * n1 + pen_points[2] * n2
  dts_warn[[v]] <- if (is.integer(dts_warn[[v]])) as.integer(pts) else pts
  if (grepl("^W[0-9]+[a-z]?_S1$", v)) dts_warn[[paste0("NT_", v)]] <- as.integer(n1 + n2)
}

write_fst(dts_warn, output_file_fst, compress = 50)
fwrite(x = dts_warn, file = output_file_csv, sep = ",", showProgress = TRUE, compress = "none")


# =====================================================================
# 4. Descriptive plots (summary of total warnings)
# All the S1 checks.
# =====================================================================
df <- dts_warn %>%
  mutate(Wtot_S1 = rowSums(select(., matches("^W[0-9]+[a-z]?_S1$")))) %>%
  count(Wtot_S1, name = "Count") %>%
  mutate(Percentage = round(100 * Count / sum(Count), 1))
# df %>% gt::gt()

ggplot(df, aes(x = factor(Wtot_S1), y = pmax(Percentage, 0.1))) +
  geom_col(width = 0.8, fill = "#00BFFF") +
  ylim(c(0, 80)) +
  labs(x = "Wtot_S1", y="Relative frequency (%)") +
  theme_bw()


