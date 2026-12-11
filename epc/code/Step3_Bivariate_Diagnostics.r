# =====================================================================
# Bivariate diagnostics
# Cross-variable checks W1_S2-W12_S2; checks on values written by the
# CENED+2 software, W20_S2-W23_S2 (section 2.13; W24_S2 is computed in
# Step 2); recurrences W30_S2 and W31_S2, recorded outside Wtot (section
# 2.14). The functions of the checks are in Additional_Functions.r.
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
library(ggplot2)
library(dplyr)

# ---------------------------------------------------------------------
# Set working directory
# ---------------------------------------------------------------------
setwd(this.dir())
source("Additional_Functions.r") 
windowsFonts(Calibri = windowsFont("Calibri")) 


# ---------------------------------------------------------------------
# Define input and output file paths
# ---------------------------------------------------------------------
input_file_fst  <- "./Data/Step2_univariate_diagnostics.fst"
output_file_fst <- "./Data/Step3_bivariate_diagnostics.fst"
output_file_rdata <- "./Data/Step3_bivariate_diagnostics.Rdata"
output_file_csv <- "./Data/Step3_bivariate_diagnostics.csv"

# ---------------------------------------------------------------------
# Options of W10_S2
# yie_ims   : I_m,s (W/m2) by ISTAT code of the province; summer
#             requirement where >= 290, zone F excluded. For another
#             region, its own values.
# yie_rule3 : rule 3, "law" (construction 2009-2015 and Y_IE > 0.20,
#             where the summer requirement applies), "old" (construction
#             after 2006 and Y_IE > 0.30, in every province) or "none".
# ---------------------------------------------------------------------
yie_ims   <- ims_province_lombardia
yie_rule3 <- "law"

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
# 2. Pairwise consistency checks (S2)
# =====================================================================

# ---------------------------------------------------------------------
# 2.1 W1_S2 — Use destination: Residential vs Non-residential
# Rule: exactly one of the two must be TRUE.
#       Penalize (1) if both are FALSE or both are TRUE.
# ---------------------------------------------------------------------
vars <- c("residenziale", "non_residenziale")

# Quick contingency (original levels preserved, include NAs)
# ftable(dts_warn[, vars], exclude = NULL)

# Create temporary 0/1 indicators (assuming "Sì" marks TRUE);
# adapt the comparison if your factors are "Yes"/"No" instead.
dts_warn <- dts_warn %>%
  mutate(
    across(all_of(vars), ~ as.integer(. == "Yes"), .names = "temp_{.col}"),
    Wtmp  = rowSums(across(starts_with("temp_"), \(z) replace(z, is.na(z), 0))),
    W1_S2 = ifelse(Wtmp == 1, 0L, 1L)  # exactly one TRUE → 0, otherwise 1
  ) %>%
  select(-starts_with("temp_"), -Wtmp)

# Post-check summary tables
# ftable(dts_warn[, c("W1_S2", vars)], exclude = NULL)
# ftable(dts_warn[, vars], exclude = NULL) %>% as.data.frame() %>% gt::gt()
# table(dts_warn$W1_S2)


# ---------------------------------------------------------------------
# S2 — Cross-variable checks
# 2.2 W2_S2 — Certificate scope:
#      Whole building vs Single unit vs Group of units
# Rule: exactly one must be TRUE (Yes); otherwise penalty = 1.
# ---------------------------------------------------------------------
vars <- c("intero_edificio", "unita_immobiliare", "gruppo_unita_immobiliari")

# Quick contingency (preserve original levels; include NAs)
# ftable(dts_warn[, vars], exclude = NULL)

dts_warn <- dts_warn %>%
  mutate(
    # Temporary 0/1 flags from "Yes"/"No"
    across(all_of(vars), ~ as.integer(. == "Yes"), .names = "temp_{.col}"),
    # Count how many are TRUE; treat NA as 0 to avoid NA propagation
    Wtmp  = rowSums(across(starts_with("temp_"), ~ replace(.x, is.na(.x), 0))),
    # Exactly one TRUE → 0 (no warning); otherwise 1 (warning)
    W2_S2 = if_else(Wtmp == 1L, 0L, 1L)
  ) %>%
  select(-starts_with("temp_"), -Wtmp)

# Post-check summary
# ftable(dts_warn[, c("W2_S2", vars)], exclude = NULL)
# ftable(dts_warn[, vars], exclude = NULL) %>% as.data.frame() %>% gt::gt()


# ---------------------------------------------------------------------
# S2 — Cross-variable checks
# 2.3 W3_S2 — Number of units vs Whole building
# Rule: one EPC per unit (DDUO 2456/2017, point 12.2;
#       step2_warn_units_rule()): 2 points to a whole building with more
#       than 10 units, or a group of units, without an admitted reason;
#       1 point to a whole building with 2 to 10 units (formal error).
#       A group of units is flagged also with a missing number of units.
# ---------------------------------------------------------------------
x1 <- "numero_unita_immobiliari"
x2 <- "intero_edificio"

# Quick contingency (include NAs)
# ftable(dts_warn[, c(x1, x2)], exclude = NULL)

dts_warn$W3_S2 <- step2_warn_units_rule(dts_warn)

# Post-check summary
# table(dts_warn$W3_S2)
# ftable(dts_warn[, c(x1, x2)], exclude = NULL) %>% as.data.frame() %>% dplyr::filter(.data[[x2]] == "Yes") %>% gt::gt()


# ---------------------------------------------------------------------
# S2 — Cross-variable checks
# 2.4 W4_S2 — Reason for certificate (motivo dell’attestato)
# Rule: step2_warn_motivation() (Additional_Functions.r). "Altro" can be
#       ticked together with one standard reason and counts as a reason
#       only when its description is filled (not empty and not "false");
#       penalty = 1 when no reason is given or when two or more standard
#       reasons are ticked. "Altro" alone with description "false" from
#       CENED+2 version 1.1.12 (sw_reason_false()) gets no penalty here
#       and is recorded in W22_S2.
# ---------------------------------------------------------------------
vars <- c(
  "nuova_costruzione",
  "passaggio_proprieta",
  "locazione",
  "ristrutturazione_importante",
  "riqualificazione_energetica",
  "oggetto_altro"
)

# Quick contingency (preserve levels; include NAs)
# ftable(dts_warn[, vars], exclude = NULL)

dts_warn$W4_S2 <- step2_warn_motivation(dts_warn, std_vars = vars[1:5], other_var = "oggetto_altro",
                                        other_txt = "oggetto_altro_txt")

# Post-check summary
# ftable(dts_warn[, c("W4_S2")], exclude = NULL)
# ftable(dts_warn[, c(vars, "W4_S2")]) %>% as.data.frame() %>% dplyr::filter(Freq > 0 & W4_S2 == 1)
# table(tolower(dts_warn$oggetto_altro_txt[dts_warn$oggetto_altro == "Yes"])) %>% sort(decreasing = TRUE) %>% head(10)


# ---------------------------------------------------------------------
# S2 — Cross-variable checks
# 2.5 W5_S2 — Global energy class vs. envelope/performance (pi, pe)
# Rules (penalty = 1 per violation; step2_warn_class_envelope()):
#   - If classe_energetica ∈ {A4, A3} and pi == "Red" → flag
#   - If classe_energetica ∈ {F, G}  and pi == "Green" → flag
#   - If classe_energetica ∈ {A4, A3} and pe == "Red" → flag
# Classes A4-A3 with a red indicator are not flagged when district
# heating, heat pump or biomass explain the class.
# Missing values are not penalized.
# ---------------------------------------------------------------------
x1 <- "classe_energetica"
x2 <- "pi"
x3 <- "pe"

# Quick contingency (include NAs)
# ftable(dts_warn[, c(x1, x2)], exclude = NULL)
# ftable(dts_warn[, c(x1, x3)], exclude = NULL)

dts_warn$W5_S2 <- step2_warn_class_envelope(dts_warn)

# Post-check summary
# table(dts_warn$W5_S2)
# table(dts_warn[, x1], dts_warn[, x2], useNA = "always")
# table(dts_warn[, x1], dts_warn[, x3], useNA = "always")


# ---------------------------------------------------------------------
# S2 — Cross-variable checks
# 2.6 W6_S2 — Energy class vs. new construction
# Rule: if nuova_costruzione == "Sì" and classe_energetica ∈ {E, F, G} → penalty = 1
# Rationale: new constructions should not exhibit low energy performance.
# Missing values are not penalized.
# ---------------------------------------------------------------------
x1 <- "classe_energetica"
x2 <- "nuova_costruzione"

# Quick contingency (include NAs)
# ftable(dts_warn[, c(x1, x2)], exclude = NULL)

dts_warn <- dts_warn %>%
  mutate(
    ce = as.character(.data[[x1]]),
    nc = as.character(.data[[x2]]),
    W6_S2 = if_else(!is.na(ce) & !is.na(nc) & nc == "Yes" & ce %in% c("E", "F", "G"), 1L, 0L)
  ) %>%
  select(-ce, -nc)

# Post-check summary
# table(dts_warn$W6_S2)
# table(dts_warn[, x1], dts_warn[, x2], useNA = "always")


# ---------------------------------------------------------------------
# S2 — Cross-variable checks
# 2.7 W7_S2 — Energy carrier vs. consumption
# Goal : Chain of the plants, from the declaration to the data
#        (step2_warn_carrier_cons_chain(), Additional_Functions.r):
#        1. one point per field of a real generator with EP of the
#           service zero;
#        2. declared carriers and renewable plants mapped to the
#           consumption items: one point per expected item that is
#           missing or <= 0. Photovoltaic and solar thermal plants read
#           from the plant type (cons_Fotovolt, cons_SolTermico), not
#           from the carrier; liquid and gaseous biomass: one of the two
#           items > 0; electricity can come from the grid or from
#           photovoltaic;
#        3. heat pump in the list of renewables without ambient energy;
#        4. summer air conditioning declared without a cooling generator;
#           mechanical ventilation declared with ventilation EP zero.
# Output: W7_S2 (integer count per row)
# Notes : Carrier columns: the twelve "<service>_vettore_energetico"
#         fields; the summary column "vettore_energetico" is not used.
# ---------------------------------------------------------------------
vett_energ_vars <- names(dts_warn)[grepl("_vettore_energetico", names(dts_warn))]

dts_warn$W7_S2 <- step2_warn_carrier_cons_chain(dts_warn, vett_energ_vars)

# Sanity checks and spot inspection for W7_S2
# table(dts_warn$W7_S2)
# table(dts_warn$W7_S2) %>% as.data.frame() %>% rename(W7_S2 = Var1) %>% gt::gt()



# ---------------------------------------------------------------------
# S2 — Cross-variable checks
# 2.8 W8_S2 — Consumption vs. energy carrier
# Goal : Chain of the plants, from the data to the declaration
#        (step2_warn_cons_carrier_chain(), Additional_Functions.r). For
#        each record, take the consumption items with x > 0 and check
#        that the corresponding energy carrier or plant type is declared.
# Rationale: any positive consumption implies a carrier or a plant that
#            produces it; otherwise the record is internally inconsistent.
# Rules : 1. fuels, district heating and biomass: carrier with the same name;
#         2. photovoltaic, solar thermal, wind, district cooling and
#            "altro" (heat pumps): plant type declared in any service;
#            solar thermal, photovoltaic or wind with no plant not flagged
#            when both fields of the renewables are full;
#         3. electricity flagged only when no plant and no electric carrier
#            are declared in any service (neither an electric carrier nor
#            the auxiliaries of a plant explain it);
#         4. heating or DHW simulated (heating_simulated(): label, or empty
#            field with efficiency 0.73; dhw_simulated(): empty field with
#            efficiency 0.57): natural gas not checked (a standard
#            natural-gas generator is simulated); an empty field that is
#            not simulated is a missing value;
#         5. EP of heating, DHW, cooling or ventilation above zero with no
#            plant declared; real cooling generator with summer air
#            conditioning declared "No".
# Output: W8_S2 = count of positive consumptions with no matching
#         carrier or plant, plus the points of rule 5.
# Notes : This is the reverse logic of W7_S2 (carrier → consumption).
# ---------------------------------------------------------------------
dts_warn$W8_S2 <- step2_warn_cons_carrier_chain(dts_warn, vett_energ_vars)

# Sanity checks and spot inspection
# table(dts_warn$W8_S2)
# colSums(step2_warn_cons_carrier(dts_warn, vett_energ_vars, by_item = TRUE))   # points by item
# table(dts_warn$W8_S2) %>% as.data.frame() %>% dplyr::rename(W8_S2 = Var1) %>% gt::gt()


# ---------------------------------------------------------------------
# S2 — Regulatory consistency checks
# 2.9 W9_S2 — Energy class vs. EPgl,nren
# Goal    : The scale of the classes is defined from a reference value S
#           (EPgl,nren,rif,standard; DDUO 2456/2017, point 16 and Table 4):
#           each class corresponds to an interval of EPgl,nren / S. Each
#           pair (EPgl,nren, class) reported in the EPC (building, «se
#           nuovi», interventions 1-7, set of interventions) bounds S; the
#           check verifies that one value of S fits all the pairs
#           (step2_warn_class_bands(), Additional_Functions.r).
# Rationale: The energy class must be consistent with EPgl,nren via the
#            reference index prescribed by regulation; any mismatch
#            undermines the reliability of the EPC.
# Output  : W9_S2 = 0/1: 1 if no value of S fits all the pairs, 0 otherwise.
# ---------------------------------------------------------------------
dts_warn$W9_S2 <- step2_warn_class_bands(dts_warn)

# Sanity checks and spot inspection
# table(dts_warn$classe_energetica, dts_warn$W9_S2)
# prop.table(table(dts_warn$classe_energetica, dts_warn$W9_S2),1)


# ---------------------------------------------------------------------
# S2 — Regulatory consistency checks
# 2.10 W10_S2 — Periodic thermal transmittance (YIE) consistency
# Goal    : For each record, validate YIE against regulatory/technical
#           expectations using construction year, new-building status,
#           and declared energy class (check_yie_consistency_rev(),
#           Additional_Functions.r).
# Rationale: Unrealistic or excessively high YIE values are incompatible
#            with modern envelope standards and high-efficiency classes;
#            flagging them improves EPC data reliability.
# Output  : W10_S2 = 1 if any rule is violated, 0 otherwise.
# Rules   : Set warn = 1 if ANY of the following holds:
#           • YIE > 1
#           • anno_costruzione ≥ 2016 AND YIE > 0.18, nuova_costruzione ==
#             "Yes" AND YIE > 0.20, only where the summer requirement
#             applies (never in Lombardy)
#           • rule 3, option yie_rule3 (see the options above)
#           • classe_energetica in {A2, A3, A4} AND YIE > 0.20, without a
#             source that explains the class
#           • YIE missing or infinite
#           • 0 < YIE < 0.008 in classes B-G
# Notes   : YIE equal to zero is in W10_S1 and W23_S2.
# ---------------------------------------------------------------------
dts_warn$W10_S2 <- check_yie_consistency_rev(dts_warn, ims = yie_ims, rule3 = yie_rule3)

# Sanity checks and spot inspection
# table(dts_warn$W10_S2)
# prop.table(table(dts_warn$W10_S2))



# ---------------------------------------------------------------------
# S2 — Regulatory consistency checks
# 2.12 W11_S2 — EPgl,nren consistency for new constructions
# Goal    : Flag new constructions with construction year from 2016 that
#           do not meet the obligations on renewable sources (DDUO
#           2456/2017, point 6.14 c; step2_warn_new_building()).
# Rules   : one point per rule:
#           1. renewable share below 50% (heating + DHW + cooling, or DHW
#              alone);
#           2. no electric plant from renewable sources.
# Output  : W11_S2 = number of rules not met (0, 1 or 2).
# ---------------------------------------------------------------------
dts_warn$W11_S2 <- step2_warn_new_building(dts_warn)
# Sanity checks and spot inspection
# table(dts_warn$W11_S2)
# prop.table(table(dts_warn$W11_S2))


# ---------------------------------------------------------------------
# S2 — Regulatory consistency checks
# 2.12b W12_S2 — Recommended interventions
# Rule    : one point per element not conforming (step2_warn_interventions()):
#           section without interventions; building without heating plant
#           and no intervention on the envelope; each intervention with
#           reachable EP zero, payback time zero or reachable EP not better
#           than the present one; set of interventions not coherent
#           (cumulative without single interventions, cumulative different
#           from the only single intervention by more than 0.05, cumulative
#           missing with two or more single interventions, cumulative worse
#           than the best single intervention by more than 0.05 when two or
#           more single interventions all improve the EP).
# Output  : W12_S2 = count of the elements not conforming.
# ---------------------------------------------------------------------
dts_warn$W12_S2 <- step2_warn_interventions(dts_warn)
# table(dts_warn$W12_S2)


# ---------------------------------------------------------------------
# S2 — Software anomalies
# 2.13 W20_S2, W21_S2, W22_S2, W23_S2, W24_S2
# Values written by the CENED+2 software that are not measurements. A
# phenomenon is recorded here if:
# - it appears or disappears with a given software version (it coincides
#   with a release date);
# - the reason for the code or the unusual value is not clearly
#   documented by the release notes or by the technical standard. For
#   example, the missing label of the simulated plants (always for DHW,
#   from version 1.1.12 for heating) is not an anomaly: the calculation of
#   the simulated efficiency is rebuilt from the standard
#   (heating_simulated(), dhw_simulated());
# - the value would change the result of the corresponding check. For
#   this reason W22_S2 records "false" only when "Altro" is the only
#   reason: with a standard reason too, the result of W4_S2 does not
#   depend on the text "false".
# The corresponding checks give no penalty to these cases; these checks
# record them, one point per EPC, so that they can be isolated from Wtot.
# Each check uses the same rule as the corresponding check (same function
# or same date, Additional_Functions.r), so the two sets of cases are the
# same:
# - W20_S2 (W2_S1): sw_empty_cons(), heating or DHW simulated from
#   version 1.1.12 (12/05/2021), at least one consumption item empty;
# - W21_S2 (W5_S1): sw_code_eff(), efficiency 999.99 with non-renewable
#   energy of the service 0, from version 1.1.11 (15/10/2019);
# - W22_S2 (W4_S2): sw_reason_false(), "Altro" as the only reason with
#   description "false", from version 1.1.12 (12/05/2021);
# - W23_S2 (W10_S1): step2_warn_sw_yie_zero(), Y_IE equal to zero before
#   version 1.1.0 (15/01/2016);
# - W24_S2 (W4l_S1): sw_factor_cons(), EP and consumptions that do not
#   add up before version 1.1.6 (17/10/2016); computed in Step 2, with
#   W4l_S1.
# Output  : 0/1 per EPC.
# ---------------------------------------------------------------------
cons_vars <- names(dts_warn)[grepl("^cons_", names(dts_warn))]
eff_vars  <- names(dts_warn)[grepl("_efficienza_media", names(dts_warn)) & !grepl("^W", names(dts_warn))]

dts_warn$W20_S2 <- step2_warn_sw_empty_cons(dts_warn, cons_vars)
dts_warn$W21_S2 <- step2_warn_sw_code_eff(dts_warn, eff_vars)
dts_warn$W22_S2 <- step2_warn_sw_reason_false(dts_warn, std_vars = vars[1:5], other_var = "oggetto_altro",
                                              other_txt = "oggetto_altro_txt")
dts_warn$W23_S2 <- step2_warn_sw_yie_zero(dts_warn)

# Sanity checks
# table(dts_warn$W20_S2); table(dts_warn$W21_S2); table(dts_warn$W22_S2)


# ---------------------------------------------------------------------
# S2 — Recurrences (outside Wtot)
# 2.14 W30_S2, W31_S2
# Recurring errors, recorded and kept outside Wtot (Step 8):
# - W30_S2: unit that declares one unit in the building
#   (step2_rec_unit_one(); the coherence at 35 kW of W8_S1, column
#   w8_coer35, is a subset);
# - W31_S2: grid electricity zero without photovoltaic and without
#   electric carriers, with a real plant (step2_rec_grid_zero()).
# ---------------------------------------------------------------------
dts_warn$W30_S2 <- step2_rec_unit_one(dts_warn)
dts_warn$W31_S2 <- step2_rec_grid_zero(dts_warn, vett_energ_vars)
# table(dts_warn$W30_S2); table(dts_warn$W31_S2); table(dts_warn$W30_S2, dts_warn$w8_coer35)


# ---------------------------------------------------------------------
# 3. Export 
# ---------------------------------------------------------------------
write_fst(dts_warn, output_file_fst, compress = 50)
save(dts_warn, carrier_cons_map, file = output_file_rdata)
fwrite(x = dts_warn, file = output_file_csv, sep = ",", showProgress = TRUE, compress = "none")


#######################
# Descriptive plots
#######################
# Compute the total number of cross-variable warnings (Wtot_S2) for each record
# by summing the individual warning indicators (W1_S2 through W12_S2 and
# W20_S2 through W24_S2; W30_S2 and W31_S2 are outside Wtot_S2).
# Then, count the frequency of each total value and calculate the corresponding percentage.
df <- dts_warn %>%
  mutate(Wtot_S2 = W1_S2 + W2_S2 + W3_S2 + W4_S2 + W5_S2 + W6_S2 +
                   W7_S2 + W8_S2 + W9_S2 + W10_S2 + W11_S2 + W12_S2 +
                   W20_S2 + W21_S2 + W22_S2 + W23_S2 + W24_S2) %>%
  count(Wtot_S2, name = "Count") %>% 
  mutate(Percentage = round(100 * Count / sum(Count), 1))

# Display the frequency table of total warnings
df %>% gt::gt()

# Generate a bar plot showing the percentage distribution of Wtot_S2
p_S2tot <- ggplot(df, aes(x = factor(Wtot_S2), y = pmax(Percentage, 0.1))) + 
  geom_col(width = 0.8, fill = "#00BFFF") + 
  ylim(c(0, 50)) +
  labs(x = "Wtot_S2", y="Relative frequency (%)") +
  theme_bw() +
  theme(
    text = element_text(size = 16, family="Calibri")
  )
dev.new()
print(p_S2tot)


emf(file = "./Figures/S2tot_density.emf", width = 9, height = 6)
print(p_S2tot)
dev.off()  

