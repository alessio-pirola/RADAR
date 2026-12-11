# ---------------------------------------------------------------------
# Tukey-style outlier flags (inner/outer fences)
# Returns an integer penalty per observation:
#   0 = no flag
#   penalty[1] for moderate outliers (1.5 * IQR)
#   penalty[2] for extreme outliers (3.0 * IQR)
# ---------------------------------------------------------------------
is_outlier_tukey <- function(x, k_tukey=c(1.5,3), penalty=c(1,2)) {
   qntls <- suppressWarnings(quantile(x, probs = c(0.25, 0.75), na.rm = T))
   if (all(!is.na(qntls)) & all(!is.infinite(qntls))) {
    iqr   <- qntls[2] - qntls[1]
    lb1    <- qntls[1] - k_tukey[1]*iqr
    ub1    <- qntls[2] + k_tukey[1]*iqr
    lb2    <- qntls[1] - k_tukey[2]*iqr
    ub2    <- qntls[2] + k_tukey[2]*iqr
    warn  <- ifelse(is.na(x), 0, ifelse(x<lb2 | x>ub2, penalty[2], ifelse(x<lb1 | x>ub1, penalty[1], 0)))
   } else {
    warn <- rep(0, length(x))
   }
   return(warn)
}

# ---------------------------------------------------------------------
# Safe base-10 logarithm helper (returns NA for non-positive values)
# --------------------------------------------------------------------
my_log10 <- function(x) {
   ifelse(x<=0, NA_real_, log10(x))
}

# ==============================================================
# Function: step1_warn_num_unit_imm()
# Purpose : Compute warning scores for the number of building units
# Notes   : Applies three checks: missingness, negativity, and outliers.
#           Uses log10(x + 1) for outlier detection. Non-positive values
#           are treated as invalid and penalized accordingly.
# ==============================================================
step1_warn_num_unit_imm <- function(x, k_tukey = c(1.5, 3), penalty = c(1, 2)) {

  # Check for missing values — assign minor penalty
  penal_mis <- penalty[1] * ifelse(is.na(x), 1L, 0L)

  # Check for null or negative values — assign major penalty
  penal_neg <- penalty[2] * ifelse(!is.na(x) & x <= 0, 1L, 0L)

  # Detect outliers using Tukey’s fences on log10(x + 1)
  penal_outlier <- is_outlier_tukey(log10(x + 1), k_tukey, penalty)

  # Total warning score (sum of all penalties)
  penal_tot <- penal_mis + penal_neg + penal_outlier

  return(penal_tot)
}


# ==============================================================
# Function: step1_warn_supvol()
# Purpose : Compute warning scores for surface and volume variables
# Notes   : Applies three checks: missingness, negativity, and outliers.
#           Uses log10(x) for outlier detection. Non-positive values
#           are handled by missing/negativity rules.
# ==============================================================
step1_warn_supvol <- function(x, k_tukey = c(1.5, 3), penalty = c(1, 2)) {

  # Check for missing values — assign minor penalty
  penal_mis <- penalty[1] * ifelse(is.na(x), 1, 0)

  # Check for negative values — assign major penalty
  penal_neg <- penalty[2] * ifelse(!is.na(x) & x < 0, 1, 0)

  # Detect outliers using Tukey’s fences on log10(x)
  penal_outlier <- is_outlier_tukey(my_log10(x), k_tukey, penalty)

  # Total warning score (sum of penalties)
  penal_tot <- penal_mis + penal_neg + penal_outlier

  return(penal_tot)
}


# =====================================================================
# Auxiliary function: step4_warn_resid_errpct
# =====================================================================
# Map percentage residual errors to discrete penalties using user-defined
# thresholds and penalties. Missing values are left unchanged (no penalty).
# ---------------------------------------------------------------------
# Intervals (right-closed):
#   (-Inf, t1]       -> 0
#   (t1, t2]         -> penalty[1]
#   (t2,  Inf)       -> penalty[2]
# =====================================================================
step4_warn_resid_errpct <- function(x, thresholds = c(5, 10),  penalty = c(1, 2), verbose = FALSE) {

  if (length(thresholds) != length(penalty)) stop("`thresholds` and `penalty` must have the same length")
  thresholds <- sort(thresholds) 

  # Discretization
  brks  <- c(-Inf, thresholds, Inf)
  labs  <- as.character(c(0, penalty))
  cut_x <- cut(x, breaks = brks, labels = labs, right = TRUE, include.lowest = TRUE)

  # Convert to numeric penalties
  penal_tot <- as.numeric(as.character(cut_x))

  return(penal_tot)
}


# #####################################################################
# PLANT-CONFIGURATION GROUPS
# Groups of EPCs with similar heating, DHW, cooling and renewable systems.
# Used to compute Tukey fences within groups (W2_S1, W4_S1, W5_S1).
# Nine groups defined by rules on the plant types (step1_groups_manual()).
# #####################################################################

# ---------------------------------------------------------------------
# Function : norm_tipo_impianto
# Purpose  : Harmonize plant-type labels: lower case, no leading or
#            trailing blanks; empty strings, NA and "impianto simulato in
#            quanto assente" become "assente".
# ---------------------------------------------------------------------
norm_tipo_impianto <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x[is.na(x) | x %in% c("", "impianto simulato in quanto assente")] <- "assente"
  return(x)
}

# ---------------------------------------------------------------------
# Function : heating_simulated
# Purpose  : Heating absent and simulated by the software. TRUE when the
#            first heating generator is labelled "impianto simulato in
#            quanto assente" or is empty with an average seasonal heating
#            efficiency of 0.73. The label is written until 11/05/2021;
#            from CENED+2 version 1.1.12 (12/05/2021) the field is left
#            empty. 0.73 is the efficiency of the standard natural-gas plant
#            simulated when heating is absent (DM 26/06/2015, Linee guida,
#            par. 2.1 and Tabella 1 of par. 5.1): 0.81 x 0.95 / 1.05. An
#            empty field with another efficiency is a missing value.
# ---------------------------------------------------------------------
heating_simulated <- function(data) {
  x     <- tolower(trimws(as.character(data$ci_tipo_impianto_1)))
  eff   <- suppressWarnings(as.numeric(data$ci_efficienza_media))
  label <- !is.na(x) & x == "impianto simulato in quanto assente"
  empty <- is.na(x) | x == ""
  return(label | (empty & !is.na(eff) & round(eff, 2) == 0.73))
}

# ---------------------------------------------------------------------
# Function : dhw_simulated
# Purpose  : Domestic hot water absent and simulated by the software (in
#            the residential sector DHW is always considered present). TRUE
#            when the DHW generator is labelled "impianto simulato in quanto
#            assente" or is empty with an average seasonal DHW efficiency of
#            0.57, the efficiency of the standard natural-gas plant
#            simulated when DHW is absent (DM 26/06/2015, Linee guida, par.
#            2.1 and Tabella 1 of par. 5.1): 0.70 x 0.85 / 1.05. An empty
#            field with another efficiency is a missing value.
# ---------------------------------------------------------------------
dhw_simulated <- function(data) {
  x     <- tolower(trimws(as.character(data$pa_tipo_impianto)))
  eff   <- suppressWarnings(as.numeric(data$pa_efficienza_media))
  label <- !is.na(x) & x == "impianto simulato in quanto assente"
  empty <- is.na(x) | x == ""
  return(label | (empty & !is.na(eff) & round(eff, 2) == 0.57))
}


# ==============================================================
# Function: step1_groups_manual()
# Purpose : Nine groups defined by rules on the plant types, applied in
#           this order (first rule that holds):
#           1. heating simulated (heating_simulated())
#                                    -> Riscaldamento assente
#           2. heat pump as first heating generator -> Pompa di calore
#           3. combustion + heat pump elsewhere (second generator, DHW or
#              renewables), with / without photovoltaic
#                                    -> Caldaia e pompa di calore con FV / senza FV
#           4. combustion + PV, solar thermal, biomass or wind
#                                    -> Caldaia con rinnovabili
#           5. combustion + DHW water heater      -> Caldaia e scaldacqua
#           6. combustion also for DHW            -> Caldaia
#           7. district heating                   -> Teleriscaldamento
#           8. everything else, also an empty first heating generator
#              that is not simulated (missing value) -> Altro
# Output  : factor with the nine groups (one value per row of data).
# ==============================================================
step1_groups_manual <- function(data) {

  simulated <- heating_simulated(data)
  ci1 <- norm_tipo_impianto(data$ci_tipo_impianto_1)
  ci2 <- norm_tipo_impianto(data$ci_tipo_impianto_2)
  pa  <- norm_tipo_impianto(data$pa_tipo_impianto)
  pfr <- cbind(norm_tipo_impianto(data$pfr_tipo_impianto_1),
               norm_tipo_impianto(data$pfr_tipo_impianto_2))

  comb      <- ci1 == "generatore a combustione"
  pdc_altro <- ci2 == "pompa di calore" | pa == "pompa di calore" | rowSums(pfr == "pompa di calore") > 0
  fv        <- rowSums(pfr == "fotovoltaico") > 0
  rinn      <- rowSums(pfr == "fotovoltaico" | pfr == "solare termico" |
                       pfr == "generatore a biomassa" | pfr == "eolico") > 0

  group <- ifelse(simulated,                            "Riscaldamento assente",
           ifelse(ci1 == "pompa di calore",             "Pompa di calore",
           ifelse(comb & pdc_altro & fv,                "Caldaia e pompa di calore con FV",
           ifelse(comb & pdc_altro,                     "Caldaia e pompa di calore senza FV",
           ifelse(comb & rinn,                          "Caldaia con rinnovabili",
           ifelse(comb & pa == "scalda-acqua",          "Caldaia e scaldacqua",
           ifelse(comb & pa == "generatore a combustione", "Caldaia",
           ifelse(ci1 == "teleriscaldamento",           "Teleriscaldamento", "Altro"))))))))

  levs <- c("Caldaia", "Caldaia e scaldacqua", "Caldaia con rinnovabili",
            "Caldaia e pompa di calore con FV", "Caldaia e pompa di calore senza FV",
            "Pompa di calore", "Teleriscaldamento", "Riscaldamento assente", "Altro")
  return(factor(group, levels = levs))
}


# #####################################################################
# UNIVARIATE CHECKS (S1) WITHIN PLANT-CONFIGURATION GROUPS
# Tukey fences are computed within the plant groups (step1_groups_manual(),
# step1_groups_undersized()); with group = NULL the fences are computed on
# the whole archive.
# #####################################################################

# ---------------------------------------------------------------------
# Function : is_code_eff
# Purpose  : Flag the codes found in the efficiency variables:
#            999.99 and values above one million.
# ---------------------------------------------------------------------
is_code_eff <- function(x) {
  !is.na(x) & (abs(x - 999.99) < 0.005 | x > 1e6)
}

# ---------------------------------------------------------------------
# Function : is_outlier_tukey_grp
# Purpose  : Tukey fences computed separately within each group.
#            Returns the same penalties as is_outlier_tukey().
# ---------------------------------------------------------------------
is_outlier_tukey_grp <- function(x, group = NULL, k_tukey = c(1.5, 3), penalty = c(1, 2)) {
  if (is.null(group)) return(is_outlier_tukey(x, k_tukey, penalty))
  warn <- ave(x, as.character(group), FUN = function(z) is_outlier_tukey(z, k_tukey, penalty))
  warn[is.na(warn)] <- 0
  return(warn)
}


# ==============================================================
# Function: step1_warn_consumo_grp()
# Purpose : W2_S1 check for one consumption variable.
# Notes   : - missing value: penalty[1], except where absent = TRUE. Step 2
#             passes the EPCs of sw_empty_cons() (heating or DHW simulated
#             from CENED+2 version 1.1.12, which leaves some consumption
#             items empty; these EPCs are recorded in W20_S2) and the items
#             of the simulated services (sim_item());
#           - negative value: penalty[2];
#           - outliers: Tukey fences on log10(consumption / heated
#             surface), computed within the plant groups.
# ==============================================================
step1_warn_consumo_grp <- function(x, area, group = NULL, absent = NULL, k_tukey = c(1.5, 3), penalty = c(1, 2)) {

  x <- as.numeric(x)
  if (is.null(absent)) absent <- rep(FALSE, length(x))

  # Missing values (not penalized when absent = TRUE) — minor penalty
  penal_mis <- penalty[1] * ifelse(is.na(x) & !absent, 1, 0)

  # Negative values — major penalty
  penal_neg <- penalty[2] * ifelse(!is.na(x) & x < 0, 1, 0)

  # Outliers: consumption per m2 of heated surface, log10, fences within groups
  x_m2 <- x / as.numeric(area)
  x_m2[!is.finite(x_m2)] <- NA
  penal_outlier <- is_outlier_tukey_grp(my_log10(x_m2), group, k_tukey, penalty)

  # Total warning score
  penal_tot <- penal_mis + penal_neg + penal_outlier
  return(penal_tot)
}


# ==============================================================
# Function: step1_warn_prest_energ_grp()
# Purpose : W4_S1 checks (also W9_S1): negative values and Tukey fences
#           on log10(x) computed within the plant groups.
# ==============================================================
step1_warn_prest_energ_grp <- function(x, group = NULL, k_tukey = c(1.5, 3), penalty = c(1, 2)) {

  x <- as.numeric(x)

  # Negative values — major penalty
  penal_neg <- penalty[2] * ifelse(!is.na(x) & x < 0, 1, 0)

  # Outliers: log10, fences within groups
  penal_outlier <- is_outlier_tukey_grp(my_log10(x), group, k_tukey, penalty)

  penal_tot <- penal_neg + penal_outlier
  return(penal_tot)
}


# ==============================================================
# Function: step1_warn_eff_grp()
# Purpose : W5_S1 check for one efficiency variable.
# Notes   : - code: values removed before computing the fences, with no
#             penalty. step1_warn_eff_service() passes sw_code_eff(), the
#             value 999.99 recorded in W21_S2, and the simulated services;
#             values above one million are treated as values. Default:
#             is_code_eff();
#           - negative values: penalty[2];
#           - outliers: Tukey fences on log10(x) within the plant groups.
# ==============================================================
step1_warn_eff_grp <- function(x, group = NULL, k_tukey = c(1.5, 3), penalty = c(1, 2), code = is_code_eff(x)) {

  x <- as.numeric(x)

  # Codes: removed from the fences, no penalty
  x[code] <- NA

  # Negative values — major penalty
  penal_neg <- penalty[2] * ifelse(!is.na(x) & x < 0, 1, 0)

  # Outliers: log10, fences within groups
  penal_outlier <- is_outlier_tukey_grp(my_log10(x), group, k_tukey, penalty)

  penal_tot <- penal_neg + penal_outlier
  return(penal_tot)
}


# #####################################################################
# REASON FOR THE CERTIFICATE (W4_S2)
# #####################################################################

# ==============================================================
# Function: step2_warn_motivation()
# Purpose : W4_S2 (reason for the certificate).
# Rules   : - standard reasons: the std_vars fields ("Yes" = ticked);
#           - "Altro" (other_var) can be ticked together with a standard
#             reason; it counts as a reason only when its description
#             (other_txt) is filled, i.e. not empty and not "false";
#           - penalty 1 when no reason is given, or when two or more
#             standard reasons are ticked;
#           - no penalty for the EPCs of
#             sw_reason_false() ("Altro" alone with description "false"
#             from CENED+2 version 1.1.12), recorded in W22_S2.
# Output  : integer 0/1 per EPC.
# ==============================================================
step2_warn_motivation <- function(data,
                                  std_vars  = c("nuova_costruzione", "passaggio_proprieta", "locazione",
                                                "ristrutturazione_importante", "riqualificazione_energetica"),
                                  other_var = "oggetto_altro",
                                  other_txt = "oggetto_altro_txt") {
  yes <- function(v) !is.na(data[[v]]) & as.character(data[[v]]) == "Yes"

  n_std <- Reduce(`+`, lapply(std_vars, yes))
  txt   <- tolower(trimws(as.character(data[[other_txt]])))
  txt[is.na(txt)] <- ""
  other_valid <- yes(other_var) & txt != "" & txt != "false"

  flag <- (n_std == 0 & !other_valid) | n_std >= 2
  flag <- flag & !sw_reason_false(data, std_vars, other_var, other_txt)
  return(as.integer(flag))
}


# #####################################################################
# ENERGY CARRIERS AND CONSUMPTION ITEMS (W7_S2, W8_S2)
# Declared energy carriers and plant types are compared with the
# consumption items in both directions:
#   W7_S2: declared carrier or renewable plant -> item expected > 0;
#   W8_S2: item > 0 -> carrier or plant type expected.
# Only rules with a documentary basis are applied; all other cases
# remain flagged (warning system, not an assessment of the EPC).
# #####################################################################

# ---------------------------------------------------------------------
# Function : norm_vettore
# Purpose  : Harmonize energy-carrier labels:
#            lower case, blanks -> "_", "rsu per teleriscaldamento" ->
#            "teleriscaldamento", "gasolio e olio combustibile" and
#            "olio combustibile" -> "gasolio"; NA -> "".
# ---------------------------------------------------------------------
norm_vettore <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x[is.na(x)] <- ""
  x <- gsub(" ", "_", x)
  x <- gsub("rsu_per_teleriscaldamento", "teleriscaldamento", x)
  x <- gsub("gasolio_e_olio_combustibile|olio_combustibile", "gasolio", x)
  return(x)
}

# ---------------------------------------------------------------------
# Carrier label -> consumption item.
# "biomasse liquide e gassose" corresponds to two items (cons_BioLiquide,
# cons_BioGassose) and is handled separately in the functions below.
# ---------------------------------------------------------------------
carrier_cons_map <- c(
  "energia_elettrica" = "cons_EnergElettr",
  "gas_naturale"      = "cons_GasNatur",
  "gpl"               = "cons_GPL",
  "gasolio"           = "cons_Gasolio",
  "carbone"           = "cons_Carbone",
  "biomasse_solide"   = "cons_BioSolide",
  "solare_termico"    = "cons_SolTermico",
  "teleriscaldamento" = "cons_TeleRisc"
)


# ==============================================================
# Function: step2_warn_cons_carrier()
# Purpose : W8_S2, item by item (used by step2_warn_cons_carrier_chain()).
#           For each EPC, count the consumption items > 0 with no matching
#           carrier or plant type.
# Rules   : 1. fossil fuels, district heating and solid biomass need the
#              carrier with the same name; liquid and gaseous biomass need
#              "biomasse liquide e gassose";
#           2. renewables and heat pumps are matched on the plant type
#              declared in any service: cons_Fotovolt -> photovoltaic;
#              cons_SolTermico -> solar thermal (plant or carrier);
#              cons_Eolico -> wind; cons_TeleRaff -> district cooling;
#              cons_Altro -> heat pump (energy extracted from the
#              environment: the item appears from CENED+2 version 1.1.2
#              of 24/02/2016, which corrects this calculation);
#           3. electricity is flagged only when no plant and no electric
#              carrier are declared in any service: then neither an
#              electric carrier nor the auxiliaries of a plant (DDUO
#              18546/2019, All. H, par. 7.2 and 8.3) can explain it. The
#              simulated plant has no electricity use of its own, because
#              the efficiencies of the standard plant include the
#              auxiliaries (DDUO 18546/2019, Allegato B, par. 1.2.1,
#              point 6);
#           4. heating or DHW simulated (heating_simulated(),
#              dhw_simulated()): natural gas is not checked, because a
#              standard natural-gas generator is simulated (DM 26/06/2015,
#              Linee guida, All. 1, par. 2.1 and Tabella 1 of par. 5.1);
#              an empty field that is not simulated is a missing value
#              and natural gas is checked.
# Output  : integer count per EPC; with by_item = TRUE, logical matrix
#           with one column per item (for inspection).
# ==============================================================
step2_warn_cons_carrier <- function(data, vett_vars, by_item = FALSE) {

  pos <- function(v) {
    x <- suppressWarnings(as.numeric(data[[v]]))
    !is.na(x) & x > 0
  }

  # Carriers and plant types declared in any service
  tipo_vars <- sub("vettore_energetico", "tipo_impianto", vett_vars)
  carriers  <- sapply(vett_vars, function(v) norm_vettore(data[[v]]))
  plants    <- sapply(tipo_vars, function(v) norm_tipo_impianto(data[[v]]))
  has_carrier <- function(lab) rowSums(carriers == lab) > 0
  has_plant   <- function(lab) rowSums(plants == lab) > 0

  # Rules 1-3: carrier or plant type expected for each item
  expected <- cbind(
    cons_EnergElettr = rowSums(plants != "assente") > 0 |   # rule 3: any plant or
                       has_carrier("energia_elettrica"),     #   electric carrier
    cons_GasNatur   = has_carrier("gas_naturale"),
    cons_GPL        = has_carrier("gpl"),
    cons_Carbone    = has_carrier("carbone"),
    cons_Gasolio    = has_carrier("gasolio"),
    cons_BioSolide  = has_carrier("biomasse_solide"),
    cons_BioLiquide = has_carrier("biomasse_liquide_e_gassose"),
    cons_BioGassose = has_carrier("biomasse_liquide_e_gassose"),
    cons_TeleRisc   = has_carrier("teleriscaldamento"),
    cons_Fotovolt   = has_plant("fotovoltaico"),
    cons_SolTermico = has_carrier("solare_termico") | has_plant("solare termico"),
    cons_Eolico     = has_plant("eolico"),
    cons_TeleRaff   = has_plant("teleraffrescamento"),
    cons_Altro      = has_plant("pompa di calore")
  )
  rm(carriers, plants)

  # Items > 0 without the expected carrier or plant
  flag <- sapply(colnames(expected), function(v) pos(v) & !expected[, v])

  # Rule 4: heating or DHW simulated, natural gas not checked
  simulated <- heating_simulated(data) | dhw_simulated(data)
  flag[, "cons_GasNatur"] <- flag[, "cons_GasNatur"] & !simulated

  if (by_item) return(flag)
  return(as.integer(rowSums(flag)))
}


# #####################################################################
# SOFTWARE ANOMALIES (W20_S2, W21_S2, W22_S2)
# Values written by the CENED+2 software that are not measurements and
# appear from a given software version (release dates from the release
# notes). The criteria for choosing these phenomena are in section 2.13
# of Step3_Bivariate_Diagnostics.r. The corresponding checks (W2_S1,
# W5_S1, W4_S2) give no penalty to these cases; W20_S2-W22_S2 record
# them, one point per EPC, so that they can be isolated from Wtot. Both
# checks call the same function below to decide which cases get no
# penalty and which are recorded, so the two sets of cases are the same.
# The option sw_code_ml decides how the multivariate checks of Steps 5, 6
# and 7 treat the code 999.99.
# #####################################################################

cened_v1_1_11 <- as.Date("2019-10-15")
cened_v1_1_12 <- as.Date("2021-05-12")

# ---------------------------------------------------------------------
# Function : ins_date
# Purpose  : Date of deposit of the EPC (data_ins) as a Date.
# ---------------------------------------------------------------------
ins_date <- function(data) {
  d <- data$data_ins
  if (!inherits(d, "Date")) d <- as.Date(as.character(d))
  return(d)
}

# ---------------------------------------------------------------------
# Function : sw_empty_cons
# Purpose  : Rule of W20_S2 and of the exclusion in W2_S1. TRUE when
#            heating or DHW is simulated (heating_simulated(),
#            dhw_simulated()) and the EPC is deposited from version 1.1.12,
#            which simulates the missing services by itself and leaves
#            some consumption items empty.
# ---------------------------------------------------------------------
sw_empty_cons <- function(data) {
  d <- ins_date(data)
  simulated <- heating_simulated(data) | dhw_simulated(data)
  return(simulated & !is.na(d) & d >= cened_v1_1_12)
}

# ---------------------------------------------------------------------
# Function : sw_code_eff
# Purpose  : Rule of W21_S2 and of the exclusion in W5_S1, for one
#            efficiency variable. TRUE when the value is 999.99, the
#            non-renewable primary energy of the same service is 0 and the
#            EPC is deposited from version 1.1.11, the first version that
#            writes this value. Variables without a non-renewable energy
#            column have no code.
#            The non-renewable energy column keeps the suffix of the
#            efficiency variable (pfr_efficienza_media_1 -> pfr_epnren_1).
# ---------------------------------------------------------------------
sw_code_eff <- function(data, eff_var) {
  x  <- suppressWarnings(as.numeric(data[[eff_var]]))
  ep <- sub("_efficienza_media", "_epnren", eff_var)
  if (!ep %in% names(data)) return(rep(FALSE, length(x)))
  en <- suppressWarnings(as.numeric(data[[ep]]))
  d  <- ins_date(data)
  return(!is.na(x) & abs(x - 999.99) < 0.005 & !is.na(en) & en == 0 &
           !is.na(d) & d >= cened_v1_1_11)
}

# ---------------------------------------------------------------------
# Function : sw_reason_false
# Purpose  : Rule of W22_S2 and of the exclusion in W4_S2. TRUE when
#            "Altro" is the only reason ticked, its description is "false"
#            and the EPC is deposited from version 1.1.12, the first
#            version that writes this text.
# ---------------------------------------------------------------------
sw_reason_false <- function(data,
                            std_vars  = c("nuova_costruzione", "passaggio_proprieta", "locazione",
                                          "ristrutturazione_importante", "riqualificazione_energetica"),
                            other_var = "oggetto_altro",
                            other_txt = "oggetto_altro_txt") {
  yes   <- function(v) !is.na(data[[v]]) & as.character(data[[v]]) == "Yes"
  n_std <- Reduce(`+`, lapply(std_vars, yes))
  txt   <- tolower(trimws(as.character(data[[other_txt]])))
  d     <- ins_date(data)
  return(yes(other_var) & n_std == 0 & !is.na(txt) & txt == "false" &
           !is.na(d) & d >= cened_v1_1_12)
}

# ==============================================================
# Function: step2_warn_sw_empty_cons()
# Purpose : W20_S2. 1 when the EPC satisfies sw_empty_cons() and at least
#           one consumption item (cons_vars) is empty.
# ==============================================================
step2_warn_sw_empty_cons <- function(data, cons_vars) {
  empty <- rowSums(sapply(cons_vars, function(v) is.na(suppressWarnings(as.numeric(data[[v]]))))) > 0
  return(as.integer(sw_empty_cons(data) & empty))
}

# ==============================================================
# Function: step2_warn_sw_code_eff()
# Purpose : W21_S2. 1 when at least one efficiency variable (eff_vars)
#           satisfies sw_code_eff().
# ==============================================================
step2_warn_sw_code_eff <- function(data, eff_vars) {
  code <- sapply(eff_vars, function(v) sw_code_eff(data, v))
  return(as.integer(rowSums(code) > 0))
}

# ==============================================================
# Function: step2_warn_sw_reason_false()
# Purpose : W22_S2. 1 when the EPC satisfies sw_reason_false().
# ==============================================================
step2_warn_sw_reason_false <- function(data, ...) {
  return(as.integer(sw_reason_false(data, ...)))
}

# ---------------------------------------------------------------------
# Option   : sw_code_ml
# Purpose  : Choice for the multivariate checks of Steps 5, 6 and 7
#            (XGBoost, EIF, autoencoder) on the code 999.99 of
#            sw_code_eff():
#            - "number" : the code enters the models as a number;
#            - "missing": the code is treated as missing. XGBoost handles
#                         missing values; EIF and autoencoder do not score
#                         the EPCs with missing values (W3_S4 and W4_S4
#                         missing, counted as 0 by Step 8);
#            - "zero"   : the code is replaced by 0, the value almost always
#                         found in the same case before CENED+2 version
#                         1.1.11.
# ---------------------------------------------------------------------
sw_code_ml <- "zero"

# ==============================================================
# Function: sw_code_ml_input()
# Purpose : Input of the models of Steps 5, 6 and 7:
#           copy of data with the code 999.99 of sw_code_eff() in the
#           efficiency variables of vars treated as chosen by sw_code_ml;
#           the other variables are unchanged.
# ==============================================================
sw_code_ml_input <- function(data, vars, choice = sw_code_ml) {
  choice <- match.arg(choice, c("number", "missing", "zero"))
  if (choice == "number") return(data)
  eff  <- vars[grepl("_efficienza_media", vars)]
  code <- lapply(setNames(eff, eff), function(v) sw_code_eff(data, v))
  for (v in eff) data[[v]][code[[v]]] <- if (choice == "missing") NA else 0
  return(data)
}


# #####################################################################
# EXTENDED ISOLATION FOREST (W3_S4), MISSING VALUES
# When heating is absent or simulated the software can leave the
# consumption items empty; the EIF then gives the same score to all
# these incomplete rows.
# #####################################################################

# ==============================================================
# Function: step4_eif_frame()
# Purpose : Prepare the EIF input of Step 6: the EPCs with exclude = TRUE
#           are not used to train the forest and are not scored (W3_S4
#           missing, counted as 0 by the sums of Step 8).
# Notes   : exclude = EPCs with missing values in the numerical variables,
#           the same EPCs that the autoencoder (Step 7) drops with
#           na.omit(). With a missing value H2O sends the EPC to the same
#           side of every split, so all these EPCs would get the same score.
# Output  : list(frame = data frame for as.h2o(), rows = logical vector,
#           TRUE for the rows of dts_EIF that are in the frame).
# ==============================================================
step4_eif_frame <- function(dts_EIF, exclude) {

  rows <- !exclude
  dts_EIF <- droplevels(dts_EIF[rows, , drop = FALSE])

  return(list(frame = dts_EIF, rows = rows))
}


# #####################################################################
# HELPERS, SIMULATED SERVICES AND PLANT GROUPS
# Functions used by the checks of Steps 2 and 3. Constants of the block:
# labels of the simulated plants and dates of the CENED+2 versions
# (release notes).
# #####################################################################

lab_absent   <- "Impianto simulato in quanto assente"
lab_undersz  <- "Impianto simulato per sottodimensionamento"
cened_v1_1_0 <- as.Date("2016-01-15")
cened_v1_1_6 <- as.Date("2016-10-17")
cened_v1_1_9 <- as.Date("2018-01-09")

# ---------------------------------------------------------------------
# Function : lab_txt
# Purpose  : Label without leading or trailing blanks; NA becomes "".
# ---------------------------------------------------------------------
lab_txt <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x)] <- ""
  return(x)
}

# ---------------------------------------------------------------------
# Function : num_val
# Purpose  : Numeric value of a column of any type.
# ---------------------------------------------------------------------
num_val <- function(x) suppressWarnings(as.numeric(as.character(x)))

# ---------------------------------------------------------------------
# Function : n_tests
# Purpose  : N(x), number of active elementary tests of each EPC (one
#            score, one system of thresholds, one penalty) over the W
#            columns in cols. S1: columns NT_<check> of Step 2; S2: the
#            points count one per test, except W3_S2 (one test with two
#            levels, 2 and 1 points); S3 and S4: one test per column
#            (levels 1-3).
# Output   : integer per EPC.
# ---------------------------------------------------------------------
n_tests <- function(data, cols) {
  one <- function(v) {
    x <- num_val(data[[if (grepl("_S1$", v)) paste0("NT_", v) else v]])
    x[is.na(x)] <- 0
    if (v == "W3_S2" || grepl("_S[34]$", v)) x <- as.numeric(x > 0)
    return(x)
  }
  s1 <- grep("_S1$", cols, value = TRUE)
  stopifnot(length(s1) == 0 || all(paste0("NT_", s1) %in% names(data)))
  return(as.integer(rowSums(matrix(sapply(cols, one), nrow = nrow(data)))))
}

# ---------------------------------------------------------------------
# Function : tukey_limits
# Purpose  : The four Tukey fences of x, computed as in
#            is_outlier_tukey(): low k_tukey[2], low k_tukey[1], high
#            k_tukey[1], high k_tukey[2].
# ---------------------------------------------------------------------
tukey_limits <- function(x, k_tukey = c(1.5, 3)) {
  qntls <- quantile(x, probs = c(0.25, 0.75), na.rm = TRUE)
  iqr   <- qntls[2] - qntls[1]
  return(unname(c(qntls[1] - k_tukey[2] * iqr, qntls[1] - k_tukey[1] * iqr,
                  qntls[2] + k_tukey[1] * iqr, qntls[2] + k_tukey[2] * iqr)))
}

# ---------------------------------------------------------------------
# Function : tukey_side_grp
# Purpose  : Side of a flagged value: "basso" below the
#            median of z in its group, "alto" above; "" when the value is
#            not flagged or z is missing.
# ---------------------------------------------------------------------
tukey_side_grp <- function(z, flag, group = NULL) {
  g <- if (is.null(group)) rep("all", length(z)) else as.character(group)
  g[is.na(g)] <- "NA"
  med <- ave(z, g, FUN = function(u) {
    if (all(is.na(u))) return(rep(NA_real_, length(u)))
    return(rep(median(u, na.rm = TRUE), length(u)))
  })
  return(ifelse(flag & !is.na(z) & !is.na(med), ifelse(z < med, "basso", "alto"), ""))
}

# ==============================================================
# Function: step1_groups_undersized()
# Purpose : The nine groups of step1_groups_manual()
#           with the plants simulated for undersizing (from CENED+2
#           version 1.1.9) read with their real generator.
# Rules   : - heating: the second generator takes the place of the first;
#             with an empty second generator the group is "Altro";
#           - DHW: the label is read as a combustion generator (Manuale
#             CENED+2, Modulo F, F.1: the simulated generator is a
#             natural-gas generator).
# Output  : factor with the nine groups.
# ==============================================================
step1_groups_undersized <- function(data) {
  cg <- c("ci_tipo_impianto_1", "ci_tipo_impianto_2", "pa_tipo_impianto",
          "pfr_tipo_impianto_1", "pfr_tipo_impianto_2", "ci_efficienza_media")
  dg <- as.data.frame(lapply(as.data.frame(data)[, cg], as.character), stringsAsFactors = FALSE)
  und_h <- lab_txt(data$ci_tipo_impianto_1) == lab_undersz
  und_w <- lab_txt(data$pa_tipo_impianto) == lab_undersz
  dg$ci_tipo_impianto_1[und_h] <- dg$ci_tipo_impianto_2[und_h]
  dg$ci_tipo_impianto_2[und_h] <- ""
  dg$pa_tipo_impianto[und_w]   <- "Generatore a combustione"
  g     <- step1_groups_manual(dg)
  levs  <- levels(g)
  group <- as.character(g)
  group[und_h & lab_txt(data$ci_tipo_impianto_2) == ""] <- "Altro"
  return(factor(group, levels = levs))
}

# ==============================================================
# Function: sim_services()
# Purpose : Services whose data are computed by the software for a
#           simulated plant, absent or undersized (DM 26/06/2015, Linee
#           guida, par. 2.1 and Tabella 1 of par. 5.1; Manuale CENED+2,
#           Modulo F). Their data do not enter the fences and get no
#           points in the S1 checks.
# Rules   : - heating: heating_simulated(), a heating generator labelled
#             undersized, or the second generator labelled absent;
#           - DHW: dhw_simulated() or the generator labelled undersized;
#           - cooling: a generator labelled absent or undersized.
# Output  : data frame with the logical columns risc, acs, raff.
# ==============================================================
sim_services <- function(data) {
  t1 <- lab_txt(data$ci_tipo_impianto_1)
  t2 <- lab_txt(data$ci_tipo_impianto_2)
  tw <- lab_txt(data$pa_tipo_impianto)
  c1 <- lab_txt(data$ce_tipo_impianto_1)
  c2 <- lab_txt(data$ce_tipo_impianto_2)
  risc <- heating_simulated(data) | t1 == lab_undersz | t2 == lab_undersz | t2 == lab_absent
  acs  <- dhw_simulated(data) | tw == lab_undersz
  raff <- c1 %in% c(lab_absent, lab_undersz) | c2 %in% c(lab_absent, lab_undersz)
  return(data.frame(risc = risc, acs = acs, raff = raff))
}

# ---------------------------------------------------------------------
# Function : sim_service
# Purpose  : Column sim_risc, sim_acs or sim_raff,
#            written by Step 2 from sim_services(); stops if missing.
# ---------------------------------------------------------------------
sim_service <- function(data, service) {
  v <- paste0("sim_", service)
  if (!v %in% names(data)) stop(v, " not found: Step 2 writes it from sim_services()")
  return(data[[v]])
}

# ---------------------------------------------------------------------
# Function : sim_item
# Purpose  : TRUE where the value of a variable comes
#            from a simulated service. Natural gas belongs to heating and
#            DHW (the simulated generator is a gas generator), grid
#            electricity to cooling.
# ---------------------------------------------------------------------
sim_item <- function(data, item) {
  if (item == "cons_GasNatur") return(sim_service(data, "risc") | sim_service(data, "acs"))
  if (item == "cons_EnergElettr") return(sim_service(data, "raff"))
  if (item %in% c("ci_epren", "ci_epnren", "ci_efficienza_media")) return(sim_service(data, "risc"))
  if (item %in% c("ce_epren", "ce_epnren", "ce_efficienza_media")) return(sim_service(data, "raff"))
  if (item %in% c("pa_epren", "pa_epnren", "pa_efficienza_media")) return(sim_service(data, "acs"))
  return(rep(FALSE, nrow(data)))
}


# #####################################################################
# W3_S1, ONE SIGNAL PER FACT (GEOMETRY)
# Five facts on surfaces and volumes: size, height, compactness (S/V),
# solar area (A_sol) and cooled share. The dispersing surface is in S/V;
# the cooled volume enters the height of the cooled part. Missing values
# get penalty[1] and negative values penalty[2], as in
# step1_warn_supvol().
# #####################################################################

# ==============================================================
# Function: step1_warn_size()
# Purpose : Size compared within the type of object.
# Rules   : - units, and groups with at most one unit: heated useful
#             surface above 240 m2 penalty[1], above 393 m2 penalty[2];
#           - whole buildings with at most four units: above 393 m2
#             penalty[1], above 542 m2 penalty[2];
#           - whole buildings with five or more units and groups with
#             more than one unit: no size signal;
#           - missing surface penalty[1], negative surface penalty[2].
# Output  : integer points per EPC.
# ==============================================================
step1_warn_size <- function(sup, n_units, whole, group_units, penalty = c(1, 2)) {
  sup  <- num_val(sup)
  nu   <- num_val(n_units)
  ie   <- lab_txt(whole) == "Yes"
  gu   <- lab_txt(group_units) == "Yes"
  m5   <- (ie & !gu & !is.na(nu) & nu >= 5) | (gu & !is.na(nu) & nu > 1)
  un   <- (!ie & !gu) | (gu & !m5)
  ie14 <- ie & !gu & !m5
  warn <- rep(0, length(sup))
  warn[un]   <- ifelse(sup[un] > 393, penalty[2], ifelse(sup[un] > 240, penalty[1], 0))
  warn[ie14] <- ifelse(sup[ie14] > 542, penalty[2], ifelse(sup[ie14] > 393, penalty[1], 0))
  warn[is.na(warn)] <- 0
  # Missing values — minor penalty; negative values — major penalty
  warn[is.na(sup)] <- penalty[1]
  warn[!is.na(sup) & sup < 0] <- penalty[2]
  return(as.integer(warn))
}

# ==============================================================
# Function: step1_warn_height()
# Purpose : Height = gross volume / useful surface.
# Rules   : - low side: penalty[1] below 2.40 m, penalty[2] below 1.50 m
#             (DM Sanita' 5/7/1975; LR Lombardia 12/2005, art. 63);
#           - high side: Tukey fences on log10(height) within the epoch of
#             construction (AnnoCostruzione), computed on the heated
#             heights; archive fences when the epoch is missing;
#           - cooled part: VolLordoRaff / SupUtileRaff, only where
#             it differs from the heated part by more than 1% in surface
#             or volume, same limits; each EPC takes the higher score;
#           - missing heated volume penalty[1], negative penalty[2] (the
#             heated surface is checked by step1_warn_size()).
# Output  : points per EPC.
# ==============================================================
step1_warn_height <- function(vol_h, sup_h, vol_c, sup_c, epoch, k_tukey = c(1.5, 3), penalty = c(1, 2)) {
  vh <- num_val(vol_h)
  sh <- num_val(sup_h)
  vc <- num_val(vol_c)
  sc <- num_val(sup_c)
  hh <- ifelse(!is.na(sh) & !is.na(vh) & sh > 0 & vh > 0, vh / sh, NA_real_)
  hc <- ifelse(!is.na(sc) & !is.na(vc) & sc > 0 & vc > 0, vc / sc, NA_real_)
  ep <- as.character(epoch)
  ep[is.na(ep)] <- "NA"
  lh <- log10(hh)
  u1 <- ave(lh, ep, FUN = function(z) rep(tukey_limits(z, k_tukey)[3], length(z)))
  u2 <- ave(lh, ep, FUN = function(z) rep(tukey_limits(z, k_tukey)[4], length(z)))
  u1[ep == "NA"] <- tukey_limits(lh, k_tukey)[3]
  u2[ep == "NA"] <- tukey_limits(lh, k_tukey)[4]
  score <- function(h) {
    low  <- ifelse(h < 1.5, penalty[2], ifelse(h < 2.4, penalty[1], 0))
    high <- ifelse(log10(h) > u2, penalty[2], ifelse(log10(h) > u1, penalty[1], 0))
    s <- low + high
    s[is.na(s)] <- 0
    return(s)
  }
  ratio <- ifelse(!is.na(sc) & sc > 0 & !is.na(sh) & sh > 0, sc / sh, NA_real_)
  dif   <- !is.na(hc) & !is.na(hh) & (abs(ratio - 1) > 0.01 | abs(vc / vh - 1) > 0.01)
  s_h <- score(hh)
  s_c <- score(hc)
  s_c[!dif] <- 0
  warn <- pmax(s_h, s_c)
  # Missing values — minor penalty; negative values — major penalty
  warn[is.na(vh)] <- penalty[1]
  warn[!is.na(vh) & vh < 0] <- penalty[2]
  return(warn)
}

# ==============================================================
# Function: step1_warn_sv()
# Purpose : Compactness S/V with an option.
# Option  : rule = "statistical" (default): Tukey fences of
#           step1_warn_supvol() (log10, archive) with its rules for
#           missing and negative values, plus penalty[1] for S/V equal
#           to zero; rule = "valle_aosta": penalty[1] outside [0.2, 1.5]
#           (Valle d'Aosta, Provvedimento dirigenziale 5302 of
#           12/10/2017).
# Output  : points per EPC.
# ==============================================================
step1_warn_sv <- function(x, rule = c("statistical", "valle_aosta"), k_tukey = c(1.5, 3), penalty = c(1, 2)) {
  rule <- match.arg(rule)
  x <- num_val(x)
  if (rule == "valle_aosta") return(penalty[1] * as.integer(!is.na(x) & (x < 0.2 | x > 1.5)))
  return(step1_warn_supvol(x, k_tukey, penalty) + penalty[1] * (!is.na(x) & x == 0))
}

# ==============================================================
# Function: step1_warn_asol()
# Purpose : Solar area A_sol,est / A_sup,utile.
# Rules   : - penalty[1] below 0.002 or above 0.12 (thresholds indicated
#             by the energy assessor);
#           - penalty[2] below 0.0011 or above 0.541: 3 IQR Tukey fences
#             on the whole archive (fixed values);
#           - A_sol equal to zero: penalty[1];
#           - missing value penalty[1], negative value penalty[2].
# Output  : integer points per EPC.
# ==============================================================
step1_warn_asol <- function(x, penalty = c(1, 2)) {
  x <- num_val(x)
  warn <- ifelse(x < 0.0011 | x > 0.541, penalty[2], ifelse(x < 0.002 | x > 0.12, penalty[1], 0))
  warn[!is.na(x) & x == 0] <- penalty[1]
  # Missing values — minor penalty; negative values — major penalty
  warn[is.na(x)] <- penalty[1]
  warn[!is.na(x) & x < 0] <- penalty[2]
  return(as.integer(warn))
}

# ==============================================================
# Function: step1_warn_cooled_share()
# Purpose : Cooled share = cooled / heated useful surface.
# Rules   : - Tukey fences on log10, both sides, computed among the EPCs
#             cooled in part (share below 0.99);
#           - a share of 0.99 or more gets no signal;
#           - no cooled surface means no cooling: no penalty.
# Notes   : the cooled surface and volume have no signal of their own;
#           the cooled volume enters the height of the cooled part.
# Output  : points per EPC.
# ==============================================================
step1_warn_cooled_share <- function(sup_c, sup_h, k_tukey = c(1.5, 3), penalty = c(1, 2)) {
  sc    <- num_val(sup_c)
  sh    <- num_val(sup_h)
  share <- ifelse(!is.na(sc) & !is.na(sh) & sc > 0 & sh > 0, sc / sh, NA_real_)
  part  <- !is.na(share) & share < 0.99
  warn  <- rep(0, length(share))
  warn[part] <- is_outlier_tukey(log10(share[part]), k_tukey, penalty)
  return(warn)
}


# #####################################################################
# W4_S1 DIVIDED BY SERVICE, CO2 (W9_S1), W4b_S1, W4l_S1
# One letter per service, the same in W4, W5 and W8: a heating, b DHW,
# c cooling, d ventilation, e lighting, f transport, g renewables; in W4
# the parts that are not services: h global EP, i exported energy, j
# reachable EP of the interventions, k EP «se nuovo», l factor between EP
# and consumptions. The DHW EP is checked by W4b_S1 and the CO2 by W9_S1.
# Columns always empty (ic, pfr) are left out. Per-variable columns keep
# the names "W4_S1_<variable>".
# #####################################################################

# ---------------------------------------------------------------------
# Non-renewable EP per unit of consumption of the carriers with a fixed
# factor, derived from the data (median of EPgl,nren x SupUtileRisc /
# consumption in the EPCs with the carrier alone or with grid electricity
# only, simulated plants left out): fP,nren of DM 26/06/2015, All. 1,
# Tab. 1 (1.05, 1.95, 1.05, 1.07, 0.20, 0.40) times the energy per unit of
# consumption used by the software (natural gas 9.94 kWh/Sm3).
# ---------------------------------------------------------------------
fp_nren_cons <- c(cons_GasNatur = 10.437003382785793, cons_EnergElettr = 1.95, cons_GPL = 13.45,
                  cons_Gasolio = 12.701, cons_BioSolide = 0.980, cons_BioLiquide = 1.960)

# ---------------------------------------------------------------------
# Monthly mean outdoor temperature of the provinces of Lombardy, by ISTAT
# code (Allegato H al DDUO 2456/2017, Allegato 1, Prospetto I); used for
# the standard DHW need of W4b_S1.
# ---------------------------------------------------------------------
temp_month_prov <- list(
  "12"  = c(12.9, 7.3, 3.3, 1.9, 5.3, 8.4, 12.5, 16.5, 20.1, 22.9, 21.9, 18.7),
  "13"  = c(11.3, 7.0, 3.6, -0.2, 3.9, 8.6, 11.9, 17.1, 20.7, 22.5, 19.8, 17.7),
  "14"  = c(11.3, 5.9, 0.6, -0.6, 3.0, 7.7, 11.5, 17.2, 20.5, 22.1, 21.0, 15.5),
  "15"  = c(14.1, 7.5, 3.5, 4.0, 7.1, 10.6, 13.4, 19.4, 22.8, 24.5, 24.3, 19.8),
  "16"  = c(12.8, 7.2, 3.3, 2.7, 5.0, 8.4, 11.4, 16.5, 21.6, 22.5, 21.7, 17.7),
  "17"  = c(13.0, 7.7, 3.5, 3.0, 3.5, 8.6, 12.1, 17.8, 21.1, 22.2, 22.0, 18.4),
  "18"  = c(14.2, 7.1, 2.5, 4.9, 1.2, 9.4, 12.5, 18.9, 22.8, 23.8, 22.6, 18.4),
  "19"  = c(12.9, 6.0, 3.2, 1.8, 3.1, 7.6, 12.3, 17.4, 21.8, 22.6, 21.6, 17.6),
  "20"  = c(12.7, 7.5, 3.4, 1.5, 2.3, 8.4, 12.9, 18.0, 22.1, 23.5, 24.6, 19.3),
  "97"  = c(14.5, 8.2, 4.2, 4.9, 4.2, 10.0, 13.9, 17.5, 22.3, 24.6, 23.7, 19.5),
  "98"  = c(14.3, 6.6, 1.7, 1.6, 4.7, 9.6, 12.8, 18.6, 22.6, 24.3, 22.8, 18.0),
  "108" = c(13.8, 9.3, 2.8, 2.9, 4.8, 8.0, 13.1, 18.0, 22.9, 24.9, 23.9, 19.1)
)

# ---------------------------------------------------------------------
# Function : step1_w4_map
# Purpose  : Check of each W4 variable (NA = left out).
# ---------------------------------------------------------------------
step1_w4_map <- function(vars) {
  ctrl <- ifelse(grepl("^ci_", vars), "W4a_S1",
          ifelse(grepl("^pa_", vars), "W4b_S1",
          ifelse(grepl("^ce_", vars), "W4c_S1",
          ifelse(grepl("^vm_", vars), "W4d_S1",
          ifelse(grepl("^ill_", vars), "W4e_S1",
          ifelse(grepl("^tpc_", vars), "W4f_S1",
          ifelse(vars %in% c("ep_gl_ren", "ep_gl_nren"), "W4h_S1",
          ifelse(vars == "energia_esportata", "W4i_S1",
          ifelse(grepl("ragg", vars), "W4j_S1",
          ifelse(vars == "y_ep_gl_nren", "W4k_S1", NA_character_))))))))))
  ctrl[grepl("^ic_|^pfr_", vars)] <- NA_character_
  return(setNames(ctrl, vars))
}

# ---------------------------------------------------------------------
# Function : same_number
# Purpose  : TRUE where ep is the same number as x
#            (fixed multiple of the standard): tolerance 1% of ep or
#            0.0051 (rounding of the data to two decimals).
# ---------------------------------------------------------------------
same_number <- function(ep, x) !is.na(ep) & ep > 0 & !is.na(x) & x > 0 & abs(ep - x) <= pmax(0.0051, 0.01 * ep)

# ---------------------------------------------------------------------
# Function : step1_warn_eph_nd
# Purpose  : Heating need EPH,nd above 1,500 kWh/m2, impossible value
#            according to the energy assessor: penalty[1], counted in
#            W4a_S1.
# ---------------------------------------------------------------------
step1_warn_eph_nd <- function(x, penalty = c(1, 2)) {
  x <- num_val(x)
  return(penalty[1] * as.integer(!is.na(x) & x > 1500))
}

# ==============================================================
# Function: step1_w4_one_signal()
# Purpose : One fact, one signal in the W4 family. Sets
#           to 0 the per-variable points ("W4_S1_<var>") of:
# Rules   : 1. the global EP (renewable or non-renewable) flagged on the
#              same side as the EP of a service (heating, cooling,
#              ventilation, lighting, transport): the global EP is the sum
#              of the EP of the services;
#           2. the renewable EP of a service when it is 24.1% of the
#              non-renewable EP (0.47 / 1.95, factors of grid electricity:
#              DM 26/06/2015, All. 1, Tab. 1; tolerance 1% or 0.0065) and
#              both are flagged on the same side;
#           3. an EP that is the same number as a consumption flagged by
#              W2_S1 on the same side: grid electricity per m2 x 0.47
#              (renewable EP) or x 1.95 (non-renewable EP); natural gas
#              per m2 x fp_nren_cons (non-renewable EP);
#           4. the EP of the set of interventions (riq_ep_gl_nren_ragg),
#              which repeats intervention 7 (Manuale CENED+2, Modulo F,
#              F|2.1-F|2.2), when intervention 7 is flagged on the same
#              side.
# Notes   : rules 1, 2 and 4 use the flags before any rule; rule 3 the
#           flags left after rules 1, 2 and 4.
# Output  : list(pts = updated points, side = sides of the counted signals).
# ==============================================================
step1_w4_one_signal <- function(data, pts, group = NULL, w2_pts, w2_side) {
  pc   <- function(v) paste0("W4_S1_", v)
  vars <- sub("^W4_S1_", "", names(pts))
  xv   <- function(v) replace(num_val(data[[v]]), sim_item(data, v), NA)
  side <- lapply(setNames(vars, vars), function(v) tukey_side_grp(my_log10(xv(v)), pts[[pc(v)]] > 0, group))
  pts0 <- pts
  sv_r <- intersect(c("ci_epren", "ce_epren", "vm_epren", "ill_epren", "tpc_epren_1", "tpc_epren_2"), vars)
  sv_n <- intersect(c("ci_epnren", "ce_epnren", "vm_epnren", "ill_epnren", "tpc_epnren_1", "tpc_epnren_2"), vars)
  # rule 1
  same_side <- function(gl, sv) {
    by_sv <- lapply(sv, function(z) pts0[[pc(z)]] > 0 & side[[z]] == side[[gl]])
    return(pts0[[pc(gl)]] > 0 & Reduce(`|`, by_sv))
  }
  rep_r <- same_side("ep_gl_ren", sv_r)
  rep_n <- same_side("ep_gl_nren", sv_n)
  # rule 2
  ratio_241 <- lapply(seq_along(sv_r), function(i) {
    r <- num_val(data[[sv_r[i]]])
    m <- num_val(data[[sv_n[i]]])
    fixed <- !is.na(r) & !is.na(m) & r > 0 & m > 0 & abs(r - 0.47 / 1.95 * m) <= pmax(0.01 * r, 0.0065)
    return(pts0[[pc(sv_r[i])]] > 0 & pts0[[pc(sv_n[i])]] > 0 & side[[sv_r[i]]] == side[[sv_n[i]]] & fixed)
  })
  pts[[pc("ep_gl_ren")]][rep_r]  <- 0
  pts[[pc("ep_gl_nren")]][rep_n] <- 0
  for (i in seq_along(sv_r)) pts[[pc(sv_r[i])]][ratio_241[[i]]] <- 0
  # rule 4
  if (all(c("riq_ep_gl_nren_ragg", "nm_ep_gl_nren_raggiung_7") %in% vars)) {
    ins <- pts0[[pc("riq_ep_gl_nren_ragg")]] > 0 & pts0[[pc("nm_ep_gl_nren_raggiung_7")]] > 0 &
           side$riq_ep_gl_nren_ragg == side$nm_ep_gl_nren_raggiung_7
    pts[[pc("riq_ep_gl_nren_ragg")]][ins] <- 0
  }
  # rule 3
  area <- num_val(data$SupUtileRisc)
  el   <- num_val(data$cons_EnergElettr) / area
  el[is.na(el)] <- 0
  gas  <- num_val(data$cons_GasNatur) / area
  gas[is.na(gas)] <- 0
  flag_e <- w2_pts$cons_EnergElettr > 0 & w2_side$cons_EnergElettr %in% c("basso", "alto")
  flag_g <- w2_pts$cons_GasNatur > 0 & w2_side$cons_GasNatur %in% c("basso", "alto")
  for (v in intersect(c("ep_gl_nren", "ep_gl_ren", sv_n, sv_r), vars)) {
    ep   <- num_val(data[[v]])
    nren <- grepl("nren", v)
    d_e  <- same_number(ep, (if (nren) 1.95 else 0.47) * el) & flag_e & side[[v]] == w2_side$cons_EnergElettr
    d_g  <- rep(FALSE, length(ep))
    if (nren) {
      d_g <- same_number(ep, fp_nren_cons[["cons_GasNatur"]] * gas) & flag_g & side[[v]] == w2_side$cons_GasNatur
    }
    pts[[pc(v)]][pts[[pc(v)]] > 0 & (d_e | d_g)] <- 0
  }
  for (v in vars) side[[v]][pts[[pc(v)]] == 0] <- ""
  return(list(pts = pts, side = side))
}

# ---------------------------------------------------------------------
# Function : biomass_present
# Purpose  : TRUE when biomass is declared as carrier in
#            one of the six carrier fields or has a consumption above zero.
# ---------------------------------------------------------------------
biomass_present <- function(data) {
  fv  <- intersect(c("ci_vettore_energetico_1", "ci_vettore_energetico_2", "ce_vettore_energetico_1",
                     "pa_vettore_energetico", "pfr_vettore_energetico_1", "pfr_vettore_energetico_2"), names(data))
  cv  <- intersect(c("cons_BioSolide", "cons_BioLiquide", "cons_BioGassose"), names(data))
  lab <- Reduce(`|`, lapply(fv, function(v) grepl("^biomass", tolower(trimws(as.character(data[[v]]))))),
                rep(FALSE, nrow(data)))
  con <- Reduce(`|`, lapply(cv, function(v) {
    x <- num_val(data[[v]])
    return(!is.na(x) & x > 0)
  }), rep(FALSE, nrow(data)))
  return(lab | con)
}

# ==============================================================
# Function: step1_warn_co2()
# Purpose : W9_S1, CO2 emissions. Tukey fences on
#           log10(emissioni_co2) within the plant groups
#           (step1_warn_prest_energ_grp()); the CO2 is a global value and
#           stays with a simulated plant.
# Rules   : - one fact, one signal: no points when the CO2 is the same
#             number (fixed multiple) as a consumption flagged by W2_S1 on
#             the same side (natural gas per m2 x 1.986, grid electricity
#             per m2 x 0.4332), or as an EP flagged and counted in the W4
#             family on the same side, both multiples of one consumption;
#           - no low-side signal when biomass is present
#             (biomass_present()): the emission factor of biomass is zero
#             (DDUO 18546/2019, Allegato 2, Prospetto III).
# Output  : points per EPC.
# ==============================================================
step1_warn_co2 <- function(data, group = NULL, w2_pts, w2_side, w4, k_tukey = c(1.5, 3), penalty = c(1, 2)) {
  co2  <- num_val(data$emissioni_co2)
  pts  <- step1_warn_prest_energ_grp(co2, group = group, k_tukey = k_tukey, penalty = penalty)
  side <- tukey_side_grp(my_log10(co2), pts > 0, group)
  pts[biomass_present(data) & side == "basso"] <- 0
  side[pts == 0] <- ""
  area <- num_val(data$SupUtileRisc)
  el   <- num_val(data$cons_EnergElettr) / area
  el[is.na(el)] <- 0
  gas  <- num_val(data$cons_GasNatur) / area
  gas[is.na(gas)] <- 0
  s_gas  <- same_number(co2, 1.986 * gas)
  s_el   <- same_number(co2, 0.4332 * el)
  flag_e <- w2_pts$cons_EnergElettr > 0 & w2_side$cons_EnergElettr %in% c("basso", "alto")
  flag_g <- w2_pts$cons_GasNatur > 0 & w2_side$cons_GasNatur %in% c("basso", "alto")
  sig    <- pts > 0
  d_w2   <- sig & ((s_gas & flag_g & side == w2_side$cons_GasNatur) |
                  (s_el & flag_e & side == w2_side$cons_EnergElettr))
  d_w4   <- rep(FALSE, length(co2))
  ep_vars <- c("ep_gl_nren", "ep_gl_ren", "ci_epnren", "ci_epren", "ce_epnren", "ce_epren", "vm_epnren", "vm_epren",
               "ill_epnren", "ill_epren", "tpc_epnren_1", "tpc_epren_1", "tpc_epnren_2", "tpc_epren_2")
  for (v in intersect(ep_vars, sub("^W4_S1_", "", names(w4$pts)))) {
    ep   <- num_val(data[[v]])
    nren <- grepl("nren", v)
    cnt  <- w4$pts[[paste0("W4_S1_", v)]] > 0 & w4$side[[v]] == side
    m_el <- same_number(ep, (if (nren) 1.95 else 0.47) * el) & s_el
    m_g  <- rep(FALSE, length(ep))
    if (nren) m_g <- same_number(ep, fp_nren_cons[["cons_GasNatur"]] * gas) & s_gas
    d_w4 <- d_w4 | (cnt & (m_el | m_g))
  }
  pts[d_w2 | d_w4] <- 0
  return(pts)
}

# ==============================================================
# Function: step1_warn_factor()
# Purpose : W4l_S1, factor between the global
#           non-renewable EP and the consumptions. The EP is the sum of
#           the consumptions times their factors over the heated surface
#           (DM 26/06/2015, All. 1, Tab. 1): the check looks at whether EP
#           and consumptions add up, not at the EP value (W4h_S1).
# Rules   : - carriers with a fixed factor (fp_nren_cons): expected EP =
#             sum(factor x consumption) / surface; Tukey fences on log10
#             of the deviation |EP / expected EP - 1|, high side,
#             penalty[1] above 1.5 IQR, penalty[2] above 3 IQR;
#           - no points below a deviation of 0.1%
#             (rounding of the data);
#           - fences within the plant groups, as in the
#             other W4 checks (the spread depends on the plant, e.g. wider
#             with PV or heat pump);
#           - district heating, alone or with grid electricity only: the
#             factor changes by network (certified by the operator, DM
#             26/06/2015, All. 1, note 4 of Tab. 1); factor = (EPgl,nren x
#             surface - 1.95 x electricity) / district heating; Tukey
#             fences on log10(factor), both sides, one set; a factor <= 0
#             gets penalty[2];
#           - no signal: simulated plants, other carriers (coal, gaseous
#             biomass, district cooling, district heating with fuels),
#             missing or zero surface or EP;
#           - one fact, one signal: the EPCs in excl (flagged by W7_S2)
#             get 0 points; the fences are computed before.
# Output  : integer points per EPC.
# ==============================================================
step1_warn_factor <- function(data, group = NULL, excl = NULL, k_tukey = c(1.5, 3), penalty = c(1, 2)) {
  n <- nrow(data)
  if (is.null(group)) group <- rep("all", n)
  if (is.null(excl)) excl <- rep(FALSE, n)
  excl[is.na(excl)] <- FALSE
  area <- num_val(data$SupUtileRisc)
  ep   <- num_val(data$ep_gl_nren)
  oth  <- c("cons_Carbone", "cons_BioGassose", "cons_TeleRisc", "cons_TeleRaff")
  cv   <- c(names(fp_nren_cons), oth)
  cons <- sapply(cv, function(v) {
    z <- num_val(data[[v]])
    z[is.na(z)] <- 0
    return(z)
  })
  if (is.null(dim(cons))) cons <- matrix(cons, nrow = n, dimnames = list(NULL, cv))
  pos   <- cons > 0
  sim   <- sim_service(data, "risc") | sim_service(data, "acs") | sim_service(data, "raff")
  ok    <- !sim & !is.na(area) & area > 0 & !is.na(ep) & ep > 0
  fixed <- ok & rowSums(pos[, names(fp_nren_cons), drop = FALSE]) > 0 & rowSums(pos[, oth, drop = FALSE]) == 0
  tlr   <- ok & pos[, "cons_TeleRisc"] &
           rowSums(pos[, setdiff(cv, c("cons_TeleRisc", "cons_EnergElettr")), drop = FALSE]) == 0
  # carriers with a fixed factor
  ep_exp <- as.vector(cons[, names(fp_nren_cons), drop = FALSE] %*% fp_nren_cons) / area
  ld <- ifelse(fixed, log10(pmax(abs(ep / ep_exp - 1), 1e-7)), NA_real_)
  g  <- as.character(group)
  g[is.na(g)] <- "NA"
  u1 <- ave(ld, g, FUN = function(z) rep(tukey_limits(z, k_tukey)[3], length(z)))
  u2 <- ave(ld, g, FUN = function(z) rep(tukey_limits(z, k_tukey)[4], length(z)))
  p_fix <- ifelse(fixed & !is.na(ld) & !is.na(u2) & ld > u2, penalty[2],
           ifelse(fixed & !is.na(ld) & !is.na(u1) & ld > u1, penalty[1], 0))
  p_fix[fixed & !is.na(ld) & ld < log10(0.001)] <- 0
  # district heating
  f_tlr <- ifelse(tlr, (ep * area - 1.95 * cons[, "cons_EnergElettr"]) / cons[, "cons_TeleRisc"], NA_real_)
  l_tlr <- ifelse(tlr & !is.na(f_tlr) & f_tlr > 0, log10(f_tlr), NA_real_)
  p_tlr <- is_outlier_tukey(l_tlr, k_tukey, penalty)
  p_tlr[is.na(p_tlr)] <- 0
  p_tlr[tlr & !is.na(f_tlr) & f_tlr <= 0] <- penalty[2]
  pts <- as.integer(ifelse(fixed, p_fix, ifelse(tlr, p_tlr, 0)))
  pts[is.na(pts) | excl] <- 0L
  return(pts)
}

# ---------------------------------------------------------------------
# Function : prov_istat
# Purpose  : ISTAT code of the province from the EPC
#            code (first three digits in the codes of 14 digits, first
#            two otherwise), the key of temp_month_prov.
# ---------------------------------------------------------------------
prov_istat <- function(cod_ape) {
  cod <- trimws(as.character(cod_ape))
  return(ifelse(nchar(cod) == 14, substr(cod, 1, 3), substr(cod, 1, 2)))
}

# ==============================================================
# Function: step1_warn_dhw_ren()
# Purpose : W4b_S1, renewable EP of DHW, two cases, with
#           Tukey fences within their own configuration; the DHW
#           non-renewable EP has no check of its own (the DHW efficiency
#           is in W5b_S1). Simulated DHW values are left out.
# Rules   : 1. high auxiliaries: combustion DHW generator with a fossil
#              carrier and no renewable source (solar thermal,
#              photovoltaic, heat pump, biomass): penalty[1] above the
#              1.5 IQR fence, penalty[2] above the 3 IQR fence; not counted
#              when eff_low is TRUE (dhw_eff_low()) or for the code 0.51 of
#              the software;
#           2. solar thermal (combustion generator with solar thermal, or
#              solar thermal as generator): contribution = renewable EP /
#              standard DHW need (Allegato H al DDUO 2456/2017, par. 5.2
#              and 5.2.1: 1.162e-3 x Vw x (40 - mean outdoor temperature of
#              the province) x 365 / surface), only units and buildings
#              with one unit; Tukey fences on log10, both sides;
#              contribution equal to zero: penalty[1] only with solar
#              thermal consumption; without consumption the zero is
#              penalized in W7_S2 (solar thermal declared without
#              consumption).
# Output  : points per EPC.
# ==============================================================
step1_warn_dhw_ren <- function(data, eff_low, prov, k_tukey = c(1.5, 3), penalty = c(1, 2)) {
  tw <- lab_txt(data$pa_tipo_impianto)
  vw <- lab_txt(data$pa_vettore_energetico)
  t1 <- lab_txt(data$ci_tipo_impianto_1)
  t2 <- lab_txt(data$ci_tipo_impianto_2)
  p1 <- lab_txt(data$pfr_tipo_impianto_1)
  p2 <- lab_txt(data$pfr_tipo_impianto_2)
  er <- replace(num_val(data$pa_epren), sim_item(data, "pa_epren"), NA)
  en <- num_val(data$pa_epnren)
  ea <- num_val(data$pa_efficienza_media)
  fos <- tw %in% c("Generatore a combustione", "Scalda-acqua", "Generatore di aria calda") &
         vw %in% c("Gas naturale", "GPL", "Gasolio e olio combustibile", "Olio combustibile", "Carbone")
  sol <- p1 == "Solare termico" | p2 == "Solare termico" | tw == "Solare termico" |
         t1 == "Solare termico" | t2 == "Solare termico"
  pv  <- p1 == "Fotovoltaico" | p2 == "Fotovoltaico"
  hp  <- p1 == "Pompa di calore" | p2 == "Pompa di calore"
  bio <- p1 == "Generatore a biomassa" | p2 == "Generatore a biomassa"
  aux_set <- fos & !sol & !pv & !hp & !bio
  sol_set <- (fos & sol) | tw == "Solare termico"
  fence <- function(x, keep) {
    l <- log10(x[keep & !is.na(x) & x > 0 & is.finite(x)])
    return(10^tukey_limits(l, k_tukey))
  }
  # 1. high auxiliaries
  lim_a <- fence(er, aux_set)
  share <- er / en
  cod51 <- !is.na(share) & abs(share - 0.241) <= 0.00241 & !is.na(ea) & round(ea, 2) == 0.51
  aux   <- aux_set & !is.na(er) & er > lim_a[3] & !eff_low & !cod51
  w_aux <- ifelse(aux, ifelse(er > lim_a[4], penalty[2], penalty[1]), 0)
  # 2. solar thermal
  d_t <- 40 - sapply(temp_month_prov, mean)[prov]
  su  <- num_val(data$SupUtileRisc)
  v_w <- ifelse(su <= 35, 50, ifelse(su <= 50, 2.667 * su - 43.33, ifelse(su <= 200, 1.067 * su + 36.67, 250)))
  q_n <- 1.162e-3 * v_w * d_t * 365 / su
  nu  <- num_val(data$numero_unita_immobiliari)
  obj <- lab_txt(data$intero_edificio) == "Yes" | lab_txt(data$gruppo_unita_immobiliari) == "Yes"
  one <- !obj | (!is.na(nu) & nu <= 1)
  cop <- er / q_n
  lim_s <- fence(cop, sol_set & one)
  cs    <- num_val(data$cons_SolTermico)
  zero  <- sol_set & !is.na(er) & er == 0 & !is.na(cs) & cs > 0
  ok    <- sol_set & one & is.finite(cop) & !is.na(cop) & cop > 0
  w_sol <- ifelse(zero, penalty[1],
           ifelse(ok & (cop < lim_s[1] | cop > lim_s[4]), penalty[2],
           ifelse(ok & (cop < lim_s[2] | cop > lim_s[3]), penalty[1], 0)))
  warn <- w_aux + w_sol
  warn[is.na(warn)] <- 0
  return(warn)
}


# #####################################################################
# W5_S1 DIVIDED BY SERVICE (W5a_S1, W5b_S1, W5c_S1)
# #####################################################################

# ---------------------------------------------------------------------
# Function : dhw_code_051
# Purpose  : Electric DHW without losses coded by the
#            software with an empty generator field: efficiency 1/1.95 =
#            0.51 and renewable share of the DHW EP 0.47/2.42 (from CENED+2
#            version 1.1.3, 05/04/2016). The value follows the rule of
#            simulated data.
# ---------------------------------------------------------------------
dhw_code_051 <- function(data) {
  eff   <- num_val(data$pa_efficienza_media)
  er    <- num_val(data$pa_epren)
  en    <- num_val(data$pa_epnren)
  share <- er / (er + en)
  ell   <- !is.na(share) & abs(share - 0.47 / 2.42) < 0.003 & !is.na(eff) & abs(eff - 1 / 1.95) < 0.006
  return(ell & lab_txt(data$pa_tipo_impianto) == "" & !sim_service(data, "acs"))
}

# ==============================================================
# Function: step1_warn_eff_service()
# Purpose : W5_S1 by service: risc (ci_efficienza_media,
#           W5a_S1), acs (pa_efficienza_media, W5b_S1), raff
#           (ce_efficienza_media, W5c_S1); the other seven efficiency
#           columns are left out (always empty or almost always zero).
#           Tukey fences within the plant groups as in step1_warn_eff_grp();
#           out of the fences, with no penalty: code 999.99 (sw_code_eff()),
#           simulated services and, for DHW, dhw_code_051().
# Rules   : - heating, first generator a combustion generator and no
#             district heating: low side penalty[1] below 0.36 instead of
#             the fence (0.83 x 0.80 x 0.866 x 0.65 / 1.05: Allegato H al
#             DDUO 2456/2017, Prospetti 8.II, 8.VIII, 11.VI; DM
#             26/06/2015, All. 1, Tab. 1; 0.80 for the regulation is an
#             estimate from Prospetto 8.IV);
#           - DHW, "Generatore a combustione": low side penalty[1] below
#             0.07 instead of the fence (limit agreed with the energy
#             assessor);
#           - heating and DHW, high side: combustion generators penalty[1]
#             above 1 only when the renewable EP of the service is below 5%
#             of the non-renewable EP (highest precalculated efficiency
#             104%, Allegato H, Prospetto 11.IX); district heating no high
#             signal (factors certified by the operator: DDUO 2456/2017,
#             points 6.3-6.6); other plants: fence, but no high signal
#             where the renewable EP is at least the non-renewable EP;
#           - cooling: fences on both sides.
# Output  : points (out = "points") or side of the signal (out = "side").
# ==============================================================
step1_warn_eff_service <- function(data, service = c("risc", "acs", "raff"), group = NULL,
                                   k_tukey = c(1.5, 3), penalty = c(1, 2), out = c("points", "side")) {
  service <- match.arg(service)
  out     <- match.arg(out)
  v    <- c(risc = "ci_efficienza_media", acs = "pa_efficienza_media", raff = "ce_efficienza_media")[[service]]
  x    <- num_val(data[[v]])
  sim  <- sim_service(data, service)
  code <- sw_code_eff(data, v) | sim
  if (service == "acs") code <- code | dhw_code_051(data)
  pts  <- step1_warn_eff_grp(x, group = group, k_tukey = k_tukey, penalty = penalty, code = code)
  xx   <- x
  xx[code] <- NA
  side <- tukey_side_grp(my_log10(xx), pts > 0, group)
  if (service %in% c("risc", "acs")) {
    pre <- if (service == "risc") "ci" else "pa"
    er  <- num_val(data[[paste0(pre, "_epren")]])
    en  <- num_val(data[[paste0(pre, "_epnren")]])
    ok  <- !is.na(x) & x > 0 & abs(x - 999.99) > 0.01 & !sim
    if (service == "risc") {
      t1   <- lab_txt(data$ci_tipo_impianto_1)
      t2   <- lab_txt(data$ci_tipo_impianto_2)
      tlr  <- ok & (t1 == "Teleriscaldamento" | t2 == "Teleriscaldamento")
      comb <- ok & t1 == "Generatore a combustione" & !tlr
      low_min <- 0.36
    } else {
      ok   <- ok & !dhw_code_051(data)
      tp   <- lab_txt(data$pa_tipo_impianto)
      tlr  <- ok & tp == "Teleriscaldamento"
      comb <- ok & tp == "Generatore a combustione"
      low_min <- 0.07
    }
    other  <- ok & !comb & !tlr
    alone  <- !is.na(er) & !is.na(en) & er < 0.05 * en
    ren_ge <- !is.na(er) & !is.na(en) & er >= en
    # high side
    hi0 <- side == "alto"
    pts[comb & hi0]  <- 0
    side[comb & hi0] <- ""
    new_hi <- comb & x > 1 & alone
    pts[new_hi]  <- penalty[1]
    side[new_hi] <- "alto"
    pts[tlr & hi0]  <- 0
    side[tlr & hi0] <- ""
    off <- other & hi0 & ren_ge
    pts[off]  <- 0
    side[off] <- ""
    # low side
    lo0 <- side == "basso"
    pts[comb & lo0]  <- 0
    side[comb & lo0] <- ""
    new_lo <- comb & x < low_min & side != "alto"
    pts[new_lo]  <- penalty[1]
    side[new_lo] <- "basso"
  }
  if (out == "side") return(side)
  return(pts)
}

# ---------------------------------------------------------------------
# Function : dhw_eff_low
# Purpose  : EPCs whose high DHW auxiliaries are not
#            counted in W4b_S1 (same cause as a low efficiency): DHW
#            efficiency flagged low by W5b_S1 (pts_w5b), or combustion
#            generator with DHW efficiency above 0 and below 0.10 (not
#            simulated, not the code of dhw_code_051()).
# ---------------------------------------------------------------------
dhw_eff_low <- function(data, pts_w5b, group = NULL, k_tukey = c(1.5, 3), penalty = c(1, 2)) {
  side <- step1_warn_eff_service(data, "acs", group = group, k_tukey = k_tukey, penalty = penalty, out = "side")
  eff  <- num_val(data$pa_efficienza_media)
  boil <- lab_txt(data$pa_tipo_impianto) == "Generatore a combustione" & !is.na(eff) & eff > 0 & eff < 0.10
  return((pts_w5b > 0 & side == "basso") | (boil & !sim_service(data, "acs") & !dhw_code_051(data)))
}


# #####################################################################
# W8_S1, NOMINAL POWER OF THE GENERATORS
# Divided by service: W8a_S1 heating, W8b_S1 DHW, W8c_S1 cooling, W8d_S1
# mechanical ventilation, W8g_S1 renewables.
# #####################################################################

# ==============================================================
# Function: step1_warn_power()
# Purpose : Power of each generator per m2 of the surface it serves
#           (cooled surface for cooling, heated surface otherwise).
# Rules   : - generators: the seven plant fields; simulated generators left
#             out, the real generator of a heating plant simulated for
#             undersizing stays; the same generator declared twice in the
#             same service is summed; the same generator (type and power)
#             in two services is counted once, in the first service;
#           - Tukey fences on log10(kW/m2) within strata group x type of
#             generator (strata with fewer than 1,000 values: all groups x
#             type);
#           - compared: all generators of whole buildings and groups of
#             units; in units, the generators up to 35 kW and, above 35 kW
#             (watts written as kW), electric water heaters and Joule
#             generators, and the photovoltaic plants (units with a
#             thermal generator above 35 kW in strata of their own;
#             Manuale CENED+2, Modulo E, par. E|11.1);
#           - electric water heaters up to 35 kW: fixed limits, penalty[1]
#             below 0.80 kW or above 3.3 kW (domestic meter, ARERA);
#           - missing or zero power: penalty[1] per generator; mechanical
#             ventilation declared with missing or zero power: penalty[1]
#             (Manuale CENED+2, Modulo E, par. E|8.1);
#           - coherence at 35 kW: not given here; recorded by W30_S2
#             (column coer35).
# Option  : boiler_rule = "statistical" (default): boilers of autonomous
#           plants with the fences of the other generators; "region":
#           penalty[1] below 0.05 or above 1 kW/m2, penalty[2] if also
#           outside the 3 IQR fence (risk factor C: DDUO 3254/2019).
# Output  : data frame with the points of risc, acs, raff, vm, rinn and the
#           logical column coer35.
# ==============================================================
step1_warn_power <- function(data, group = NULL, boiler_rule = c("statistical", "region"),
                             k_tukey = c(1.5, 3), penalty = c(1, 2)) {
  boiler_rule <- match.arg(boiler_rule)
  n   <- nrow(data)
  grp <- if (is.null(group)) rep("all", n) else as.character(group)
  slot <- data.frame(
    serv = c("riscaldamento", "riscaldamento", "acqua calda", "raffrescamento", "raffrescamento",
             "rinnovabili", "rinnovabili"),
    ords = c(1, 1, 2, 3, 3, 4, 4),
    tipo = c("ci_tipo_impianto_1", "ci_tipo_impianto_2", "pa_tipo_impianto", "ce_tipo_impianto_1",
             "ce_tipo_impianto_2", "pfr_tipo_impianto_1", "pfr_tipo_impianto_2"),
    pot  = c("ci_potenza_nominale_1", "ci_potenza_nominale_2", "pa_potenza_nominale", "ce_potenza_nominale_1",
             "ce_potenza_nominale_2", "pfr_potenza_nominale_1", "pfr_potenza_nominale_2"),
    vet  = c("ci_vettore_energetico_1", "ci_vettore_energetico_2", "pa_vettore_energetico",
             "ce_vettore_energetico_1", "ce_vettore_energetico_2", "pfr_vettore_energetico_1",
             "pfr_vettore_energetico_2"),
    stringsAsFactors = FALSE)
  risc_sim <- heating_simulated(data)
  acs_sim  <- dhw_simulated(data)
  # one row per declared generator
  gen <- do.call(rbind, lapply(seq_len(nrow(slot)), function(k) {
    s <- slot[k, ]
    x <- data.frame(id = seq_len(n), servizio = s$serv, ords = s$ords, tipo = lab_txt(data[[s$tipo]]),
                    vettore = lab_txt(data[[s$vet]]), pot = num_val(data[[s$pot]]), stringsAsFactors = FALSE)
    esc <- startsWith(x$tipo, "Impianto simulato") | (s$serv == "riscaldamento" & risc_sim) |
           (s$serv == "acqua calda" & acs_sim)
    return(x[!esc & (!is.na(x$pot) | x$tipo != ""), ])
  }))
  wh <- gen$tipo == "Scalda-acqua"
  gen$tipo[wh] <- ifelse(gen$vettore[wh] == "Energia elettrica", "Scalda-acqua elettrico",
                         "Scalda-acqua a combustibile")
  # the same generator declared twice in the same service is summed
  key   <- paste(gen$id, gen$servizio, gen$ords, gen$tipo, sep = "\r")
  first <- !duplicated(key)
  p_sum <- rowsum(ifelse(is.na(gen$pot), 0, gen$pot), key, reorder = FALSE)
  p_nok <- rowsum(as.integer(!is.na(gen$pot)), key, reorder = FALSE)
  agg   <- gen[first, c("id", "servizio", "ords", "tipo")]
  agg$pot <- p_sum[key[first], 1]
  agg$pot[p_nok[key[first], 1] == 0] <- NA_real_
  agg <- agg[order(agg$id, agg$ords), ]
  # the same generator (type and power) in two services is counted once
  agg$chiave <- paste(agg$tipo, ifelse(is.na(agg$pot), "NA", as.character(round(agg$pot, 1))))
  u <- agg[!duplicated(paste(agg$id, agg$chiave, sep = "\r")), ]
  sr <- num_val(data$SupUtileRisc)
  sf <- num_val(data$SupUtileRaff)
  ie <- lab_txt(data$intero_edificio) == "Yes"
  gu <- lab_txt(data$gruppo_unita_immobiliari) == "Yes"
  nu <- num_val(data$numero_unita_immobiliari)
  u$area <- ifelse(u$servizio == "raffrescamento", sf[u$id], sr[u$id])
  u$zz   <- ifelse(!is.na(u$pot) & u$pot > 0 & !is.na(u$area) & u$area > 0, log10(u$pot / u$area), NA_real_)
  u$manc <- as.integer(is.na(u$pot) | u$pot == 0)
  u$oggetto <- ifelse(ie[u$id] | gu[u$id], "intero edificio o gruppo",
               ifelse(!is.na(nu[u$id]) & nu[u$id] == 1, "unita, dichiara 1", "unita, dichiara piu"))
  u$ramo <- ifelse(u$oggetto == "intero edificio o gruppo", "A",
            ifelse(u$servizio != "rinnovabili", ifelse(!is.na(u$pot) & u$pot > 35, "B", "A"), "B"))
  u$fvu  <- u$servizio == "rinnovabili" & u$tipo == "Fotovoltaico" & u$oggetto != "intero edificio o gruppo"
  u$ele  <- u$tipo %in% c("Scalda-acqua elettrico", "Generatore ad effetto joule")
  u$b35  <- u$ramo == "B" & u$servizio != "rinnovabili"
  centr  <- unique(u$id[u$b35 & !u$ele])
  u$ts   <- ifelse(u$fvu & u$id %in% centr, "Fotovoltaico, unita' con impianto centralizzato", u$tipo)
  u$dentro <- u$ramo == "A" | (u$b35 & u$ele) | u$fvu
  # Tukey fences within strata group x type of generator
  cmp <- u[u$dentro, ]
  s1  <- paste(grp[cmp$id], cmp$ts, sep = " | ")
  n1  <- table(s1[!is.na(cmp$zz)])
  strato <- ifelse(s1 %in% names(n1)[n1 >= 1000], s1, paste("tutti i gruppi", cmp$ts, sep = " | "))
  u$punti <- 0
  u$punti[u$dentro] <- is_outlier_tukey_grp(cmp$zz, group = strato, k_tukey = k_tukey, penalty = penalty)
  # electric water heaters up to 35 kW: fixed limits
  ewh <- u$tipo == "Scalda-acqua elettrico" & !is.na(u$pot) & u$pot > 0 & u$pot <= 35
  u$punti[ewh] <- as.numeric(u$pot[ewh] < 0.8 | u$pot[ewh] > 3.3) * penalty[1]
  # boilers of autonomous plants: option of the Region
  if (boiler_rule == "region") {
    kwm2 <- u$pot / u$area
    auto <- u$ramo == "A" & (u$oggetto != "intero edificio o gruppo" | (!gu[u$id] & !is.na(nu[u$id]) & nu[u$id] == 1))
    sel  <- auto & u$tipo == "Generatore a combustione" & u$servizio != "raffrescamento" & !is.na(kwm2) & kwm2 > 0
    u$punti[sel] <- ifelse(kwm2[sel] < 0.05 | kwm2[sel] > 1,
                           ifelse(u$punti[sel] == penalty[2], penalty[2], penalty[1]), 0)
  }
  coer <- u$oggetto == "unita, dichiara 1" & u$servizio %in% c("riscaldamento", "acqua calda") &
          !is.na(u$pot) & u$pot > 35
  by_service <- function(s) {
    v <- u$servizio == s
    p <- rowsum(u$punti[v] + u$manc[v] * penalty[1], u$id[v])
    w <- rep(0, n)
    w[as.integer(rownames(p))] <- p[, 1]
    return(w)
  }
  vm_pot <- num_val(data$vm_potenza_nominale)
  vm <- lab_txt(data$ventilazione_meccanica) == "Yes" & (is.na(vm_pot) | vm_pot == 0)
  coer35 <- rep(FALSE, n)
  coer35[unique(u$id[coer])] <- TRUE
  return(data.frame(risc = by_service("riscaldamento"), acs = by_service("acqua calda"),
                    raff = by_service("raffrescamento"), vm = penalty[1] * as.integer(vm),
                    rinn = by_service("rinnovabili"), coer35 = coer35))
}


# #####################################################################
# W10_S1, Y_IE EQUAL TO ZERO (OMITTED DATUM)
# #####################################################################

# ==============================================================
# Function: step1_warn_yie_zero()
# Purpose : Periodic thermal transmittance Y_IE equal to
#           zero in the EPCs deposited from 15/01/2016 (CENED+2 version
#           1.1.0, which makes the NZEB section with Y_IE definitive):
#           omitted datum, penalty[1]. Earlier zeros are recorded by
#           W23_S2 (software).
# Output  : points per EPC.
# ==============================================================
step1_warn_yie_zero <- function(y_ie, d_ins, penalty = c(1, 2)) {
  y <- num_val(y_ie)
  return(penalty[1] * as.integer(!is.na(y) & y == 0 & !is.na(d_ins) & d_ins >= cened_v1_1_0))
}


# #####################################################################
# CROSS-VARIABLE CHECKS (S2)
# Functions called by Step 3; step2_warn_carrier_cons_chain() is also
# called by Step 2 for the exclusion of W4l_S1. Uses the helpers and
# constants defined above.
# #####################################################################

w12_no_plant_from <- as.Date("2015-10-21")
w12_exempt_from   <- as.Date("2020-01-04")

# ---------------------------------------------------------------------
# Function : plant_real
# Purpose  : A plant field holds a real generator (not
#            empty, not "Impianto simulato ...").
# ---------------------------------------------------------------------
plant_real <- function(x) {
  lab <- lab_txt(x)
  return(lab != "" & !startsWith(lab, "Impianto simulato"))
}

# ---------------------------------------------------------------------
# Function : plant_simul
# Purpose  : A plant field holds a simulated generator.
# ---------------------------------------------------------------------
plant_simul <- function(x) startsWith(lab_txt(x), "Impianto simulato")

# ---------------------------------------------------------------------
# Function : ep_service
# Purpose  : EP of a service (renewable + non-renewable;
#            missing values count as 0).
# ---------------------------------------------------------------------
ep_service <- function(data, pre) {
  e_r <- num_val(data[[paste0(pre, "_epren")]])
  e_n <- num_val(data[[paste0(pre, "_epnren")]])
  e_r[is.na(e_r)] <- 0
  e_n[is.na(e_n)] <- 0
  return(e_r + e_n)
}

# ==============================================================
# Function: step2_warn_units_rule()
# Purpose : W3_S2, rule of one EPC per unit (DDUO 2456/2017, point 12.2).
# Rules   : - penalty 2: whole building with more than 10 units, or group
#             of units, without an admitted reason (energy service
#             contract, "servizio energia" or "servizio energia plus";
#             management contract of the heating plants of public
#             buildings), read in the text of the reason "Altro";
#           - penalty 1: whole building with 2 to 10 units, formal error.
#             Garages, cellars and storage rooms are not counted in the
#             number of units (CENED FAQ collection of 16/03/2023, question
#             on the "Numero di subalterni presenti nel fabbricato");
#           - a whole building with more than 10 units and an admitted
#             reason is an admitted case: no penalty.
# Output  : integer points per EPC.
# ==============================================================
step2_warn_units_rule <- function(data) {
  ie   <- lab_txt(data$intero_edificio) == "Yes"
  gu   <- lab_txt(data$gruppo_unita_immobiliari) == "Yes"
  nu   <- num_val(data$numero_unita_immobiliari)
  txt  <- tolower(lab_txt(data$oggetto_altro_txt))
  amm  <- grepl("servizio energia|servizio plus|gestione", txt)
  viol <- (ie & !is.na(nu) & nu > 10 & !amm) | (gu & !amm)
  form <- ie & !is.na(nu) & nu > 1 & nu <= 10 & !viol
  return(as.integer(2L * viol + form))
}

# ---------------------------------------------------------------------
# Function : source_explains
# Purpose  : District heating, heat pump or biomass in a plant field
#            (type or carrier; heating, DHW, list of renewables): the
#            class pushed by the source is an explanation (indication of
#            the energy assessor).
# ---------------------------------------------------------------------
source_explains <- function(data) {
  tp <- lapply(c("ci_tipo_impianto_1", "ci_tipo_impianto_2", "pa_tipo_impianto",
                 "pfr_tipo_impianto_1", "pfr_tipo_impianto_2"), function(v) lab_txt(data[[v]]))
  vt <- lapply(c("ci_vettore_energetico_1", "ci_vettore_energetico_2", "pa_vettore_energetico",
                 "pfr_vettore_energetico_1", "pfr_vettore_energetico_2"), function(v) lab_txt(data[[v]]))
  has_t <- function(pat) Reduce(`|`, lapply(tp, function(x) grepl(pat, x)))
  has_v <- function(pat) Reduce(`|`, lapply(vt, function(x) grepl(pat, x)))
  return(has_t("Teleriscaldamento") | has_v("Teleriscaldamento") | has_t("Pompa di calore") |
         has_t("biomassa") | has_v("Biomass"))
}

# ==============================================================
# Function: step2_warn_class_envelope()
# Purpose : W5_S2, energy class vs. quality indicators of the envelope
#           (penalty 1 per violation).
# Rules   : - classes A4-A3 with red winter or red summer quality
#             indicator, only without a source that explains the class
#             (source_explains());
#           - classes F-G with green winter indicator.
# Output  : integer count per EPC.
# ==============================================================
step2_warn_class_envelope <- function(data) {
  ce   <- lab_txt(data$classe_energetica)
  pi_c <- lab_txt(data$pi)
  pe_c <- lab_txt(data$pe)
  ex   <- source_explains(data)
  a43  <- ce %in% c("A4", "A3")
  v1 <- a43 & pi_c == "Red" & !ex
  v2 <- ce %in% c("F", "G") & pi_c == "Green"
  v3 <- a43 & pe_c == "Red" & !ex
  return(as.integer(v1) + as.integer(v2) + as.integer(v3))
}

# ==============================================================
# Function: step2_warn_carrier_cons_chain()
# Purpose : W7_S2, chain of the plants, from the declaration to the data.
# Rules   : 1. real generator of heating, cooling or DHW with EP of the
#              service equal to zero (code 999.99 of sw_code_eff()
#              excluded): one point per field;
#           2. declared carrier or renewable plant whose consumption item
#              is missing or <= 0: photovoltaic and solar thermal plants
#              read from the plant type, the other plants from the
#              carrier; liquid and gaseous biomass flagged only when both
#              items are missing or <= 0; electricity only when grid and
#              photovoltaic electricity are both missing or <= 0. One
#              point per missing item; biomass only when it is the only
#              real heating generator, with no undersizing label;
#              photovoltaic without self-consumption not flagged when there
#              is exported energy and grid electricity is zero (DM
#              26/06/2015, All. 1, par. 1.1 d; Allegato H al DDUO
#              2456/2017, par. 11.4.2 and 11.4.2.1);
#           3. heat pump in the list of renewables with ambient energy
#              (cons_Altro) zero or missing, from CENED+2 version 1.1.9,
#              when the heat pump is the only real heating generator and
#              there is no undersizing label (Allegato H al DDUO
#              2456/2017);
#           4. summer air conditioning declared with no cooling generator;
#              mechanical ventilation declared with EP of ventilation zero.
# Output  : integer count per EPC.
# ==============================================================
step2_warn_carrier_cons_chain <- function(data, vett_vars) {
  n    <- nrow(data)
  z0   <- function(v) {
    x <- num_val(data[[v]])
    x[is.na(x)] <- 0
    return(x)
  }
  bad  <- function(v) {
    x <- num_val(data[[v]])
    return(is.na(x) | x <= 0)
  }
  grid <- z0("cons_EnergElettr")
  expo <- z0("energia_esportata")
  miss <- list(cons_EnergElettr = bad("cons_EnergElettr") & bad("cons_Fotovolt"),
               cons_BioLG       = bad("cons_BioLiquide") & bad("cons_BioGassose"))
  for (it in setdiff(unname(carrier_cons_map), "cons_EnergElettr")) miss[[it]] <- bad(it)
  miss$cons_Fotovolt   <- bad("cons_Fotovolt") & !(expo > 0 & grid <= 0)
  miss$cons_SolTermico <- bad("cons_SolTermico")
  tipo_di <- function(v) sub("vettore_energetico", "tipo_impianto", v)
  pre_di  <- function(v) sub("_vettore_energetico.*", "", v)
  item <- sapply(vett_vars, function(v) {
    carrier <- norm_vettore(data[[v]])
    plant   <- rep("assente", n)
    if (grepl("^pfr_", v)) plant <- norm_tipo_impianto(data[[tipo_di(v)]])
    f <- (plant == "fotovoltaico" & miss$cons_Fotovolt) | (plant == "solare termico" & miss$cons_SolTermico)
    other <- !(plant %in% c("fotovoltaico", "solare termico"))
    for (lab in names(carrier_cons_map)) f <- f | (other & carrier == lab & miss[[carrier_cons_map[[lab]]]])
    f  <- f | (other & carrier == "biomasse_liquide_e_gassose" & miss$cons_BioLG)
    e  <- rep(FALSE, n)
    s  <- pre_di(v)
    tv <- tipo_di(v)
    if (s %in% c("ci", "ce", "pa") && tv %in% names(data)) {
      e <- plant_real(data[[tv]]) & ep_service(data, s) == 0 & !sw_code_eff(data, paste0(s, "_efficienza_media"))
    }
    out <- unname(carrier_cons_map[carrier])
    out[carrier == "biomasse_liquide_e_gassose"] <- "cons_BioLG"
    out[plant == "fotovoltaico"]   <- "cons_Fotovolt"
    out[plant == "solare termico"] <- "cons_SolTermico"
    out[!(f & !e)] <- NA
    out[e] <- paste0("E_", v)
    return(out)
  })
  if (is.null(dim(item))) item <- matrix(item, nrow = n)
  t1 <- lab_txt(data$ci_tipo_impianto_1)
  t2 <- lab_txt(data$ci_tipo_impianto_2)
  ta <- lab_txt(data$pa_tipo_impianto)
  lab_bio <- "Generatore a biomassa"
  lab_hp  <- "Pompa di calore"
  und <- t1 == lab_undersz | t2 == lab_undersz | ta == lab_undersz
  # rule 2: biomass only when it is the only real heating generator
  other_b  <- (plant_real(t1) & t1 != lab_bio) | (plant_real(t2) & t2 != lab_bio)
  bio_only <- (t1 == lab_bio | t2 == lab_bio) & !other_b & !und
  bio_item <- !is.na(item) & item %in% c("cons_BioSolide", "cons_BioLG")
  dim(bio_item) <- dim(item)
  item[bio_item & !bio_only] <- NA
  # rule 1: one point per field
  n_e <- rowSums(matrix(startsWith(item, "E_"), nrow = n), na.rm = TRUE)
  # rule 2: one point per missing item
  it2 <- item
  it2[!is.na(it2) & startsWith(it2, "E_")] <- NA
  keys <- sort(unique(it2[!is.na(it2)]))
  n_items <- rep(0, n)
  if (length(keys)) n_items <- rowSums(sapply(keys, function(k) rowSums(it2 == k, na.rm = TRUE) > 0))
  # rule 3: heat pump, only heating generator
  r1 <- lab_txt(data$pfr_tipo_impianto_1)
  r2 <- lab_txt(data$pfr_tipo_impianto_2)
  d_ins   <- ins_date(data)
  ambient <- num_val(data$cons_Altro)
  other_h <- (plant_real(t1) & t1 != lab_hp) | (plant_real(t2) & t2 != lab_hp)
  hp_only <- (r1 == lab_hp | r2 == lab_hp) & !is.na(d_ins) & d_ins >= cened_v1_1_9 & (is.na(ambient) | ambient <= 0) &
             !und & !other_h & !heating_simulated(data) & (t1 == lab_hp | t2 == lab_hp)
  # rule 4: cooling and ventilation declared
  flc    <- lab_txt(data$climatizzazione_estiva)
  flv    <- lab_txt(data$ventilazione_meccanica)
  gc_any <- lab_txt(data$ce_tipo_impianto_1) != "" | lab_txt(data$ce_tipo_impianto_2) != ""
  extra  <- as.integer(flc == "Yes" & !gc_any) + as.integer(flv == "Yes" & ep_service(data, "vm") == 0)
  return(as.integer(n_e + n_items + hp_only + extra))
}

# ==============================================================
# Function: step2_warn_cons_carrier_chain()
# Purpose : W8_S2, chain of the plants, from the data to the declaration.
# Rules   : - the rules of step2_warn_cons_carrier(), item by item;
#             consumption of solar thermal, photovoltaic or wind with no
#             plant not flagged when both fields of the renewables are
#             full (a third plant does not appear, its consumption does);
#           - EP of heating or DHW above zero with no plant (not
#             simulated; DHW of dhw_code_051() excluded);
#           - cooling EP above zero with no cooling generator;
#           - real cooling generator with summer air conditioning declared
#             "No";
#           - ventilation EP above zero without mechanical ventilation
#             declared.
# Output  : integer count per EPC.
# ==============================================================
step2_warn_cons_carrier_chain <- function(data, vett_vars) {
  items <- step2_warn_cons_carrier(data, vett_vars, by_item = TRUE)
  full  <- lab_txt(data$pfr_tipo_impianto_1) != "" & lab_txt(data$pfr_tipo_impianto_2) != ""
  for (v in intersect(c("cons_SolTermico", "cons_Fotovolt", "cons_Eolico"), colnames(items))) {
    items[, v] <- items[, v] & !full
  }
  flc     <- lab_txt(data$climatizzazione_estiva)
  flv     <- lab_txt(data$ventilazione_meccanica)
  ci_real <- plant_real(data$ci_tipo_impianto_1) | plant_real(data$ci_tipo_impianto_2)
  ci_sim  <- plant_simul(data$ci_tipo_impianto_1) | plant_simul(data$ci_tipo_impianto_2)
  ce_real <- plant_real(data$ce_tipo_impianto_1) | plant_real(data$ce_tipo_impianto_2)
  gc_any  <- lab_txt(data$ce_tipo_impianto_1) != "" | lab_txt(data$ce_tipo_impianto_2) != ""
  no_ci <- !ci_real & !ci_sim & !heating_simulated(data) & ep_service(data, "ci") > 0
  no_pa <- !plant_real(data$pa_tipo_impianto) & !plant_simul(data$pa_tipo_impianto) & !dhw_simulated(data) &
           !dhw_code_051(data) & ep_service(data, "pa") > 0
  no_ce <- !gc_any & ep_service(data, "ce") > 0
  n_ep  <- as.integer(no_ci) + as.integer(no_pa) + as.integer(no_ce) + as.integer(ce_real & flc == "No") +
           as.integer(flv != "Yes" & ep_service(data, "vm") > 0)
  return(as.integer(rowSums(items) + n_ep))
}

# ==============================================================
# Function: step2_warn_class_bands()
# Purpose : W9_S2, the classes of the EPC are not coherent with each
#           other. The scale of the classes is defined from a reference
#           value S (EPgl,nren,rif,standard); the EP «se nuovi» is not
#           this reference.
# Rules   : - each pair (EPgl,nren, class) computed on the scale of the
#             building bounds the reference S of the scale (DDUO 2456/2017,
#             point 16 and Tabella 4): lo < EP/S <= hi, so EP/hi <= S <
#             EP/lo (tolerance 0.5%);
#           - pairs: building, «se nuovi», interventions 1-7, set of
#             interventions;
#           - left out: intervention 4 (summer air conditioning) when the
#             building has no cooling, and intervention 5 (they add a
#             service and change the reference: point 16.4); intervention
#             7 and the set when one of these two is among the single
#             interventions;
#           - penalty 1 when no value of S fits all the pairs.
# Output  : integer 0/1 per EPC.
# ==============================================================
step2_warn_class_bands <- function(data) {
  n     <- nrow(data)
  lev_a <- c("A4", "A3", "A2", "A1", "B", "C", "D", "E", "F", "G")
  lo_a  <- c(0, .4, .6, .8, 1, 1.2, 1.5, 2, 2.6, 3.5)
  hi_a  <- c(.4, .6, .8, 1, 1.2, 1.5, 2, 2.6, 3.5, Inf)
  tol_a <- 1.005
  numc  <- function(x) suppressWarnings(as.numeric(gsub(",", ".", as.character(x))))
  raf <- (numc(data$ce_epnren) + numc(data$ce_epren)) > 0
  raf[is.na(raf)] <- FALSE
  r4  <- lab_txt(data$ds_tipo_intervento_4) != ""
  r5  <- lab_txt(data$ds_tipo_intervento_5) != ""
  ex4 <- r4 & !raf
  excum <- ex4 | r5
  pairs <- list(list(numc(data$ep_gl_nren), match(lab_txt(data$classe_energetica), lev_a), rep(FALSE, n)),
                list(numc(data$y_ep_gl_nren), match(lab_txt(data$y_classe_energetica), lev_a), rep(FALSE, n)),
                list(numc(data$riq_ep_gl_nren_ragg), match(lab_txt(data$riq_classe_ragg), lev_a), excum))
  for (k in 1:7) {
    ck <- numc(data[[paste0("ds_classe_raggiungibile_", k)]])
    ck[!is.na(ck) & (ck < 1 | ck > 10 | ck != round(ck))] <- NA
    ex <- if (k == 4) ex4 else if (k == 5) rep(TRUE, n) else if (k == 7) excum else rep(FALSE, n)
    pairs[[length(pairs) + 1]] <- list(numc(data[[paste0("nm_ep_gl_nren_raggiung_", k)]]), as.integer(ck), ex)
  }
  lo <- rep(0, n)
  hi <- rep(Inf, n)
  for (p in pairs) {
    e1 <- p[[1]]
    ic <- p[[2]]
    v  <- !is.na(e1) & e1 > 0 & !is.na(ic) & !p[[3]]
    lo[v] <- pmax(lo[v], e1[v] / hi_a[ic[v]] / tol_a)
    hi[v] <- pmin(hi[v], ifelse(lo_a[ic[v]] > 0, e1[v] / lo_a[ic[v]] * tol_a, Inf))
  }
  return(as.integer(lo > hi))
}

# ---------------------------------------------------------------------
# Constant : ims_province_lombardia
# Purpose  : Mean monthly irradiance on the horizontal
#            plane in the month of maximum summer insolation, I_m,s
#            (W/m2), by ISTAT code of the province (prov_istat()), for
#            the summer requirement of W10_S2. Values: Hd + Hb of the
#            month of maximum (MJ/m2 per day) / 0.0864, from DDUO
#            6480/2015, Allegato H, Allegato 1, Prospetto III (all
#            below 290). For another region, its own values.
# ---------------------------------------------------------------------
ims_province_lombardia <- c("12" = 284.7, "13" = 262.7, "14" = 241.9, "15" = 269.7, "16" = 250.0, "17" = 284.7,
                            "18" = 274.3, "19" = 259.3, "20" = 278.9, "97" = 270.8, "98" = 278.9, "108" = 277.8)

# ==============================================================
# Function: check_yie_consistency_rev()
# Purpose : W10_S2, periodic thermal transmittance Y_IE.
# Rules   : penalty 1 if
#           - Y_IE > 1 (plausible limit);
#           - construction year from 2016 and Y_IE > 0.18; new construction
#             and Y_IE > 0.20; only where the summer requirement applies:
#             I_m,s of the province >= 290 W/m2, climatic zone F excluded
#             (DM 26/06/2015, requisiti minimi, Allegato 1, par. 3.3,
#             point 4 b); never in Lombardy;
#           - rule 3, option rule3: "law" (default), construction from 2009
#             to 2015 and Y_IE > 0.20 where the summer requirement applies
#             (DGR VIII/8745/2008, DPR 59/2009: 0.20 for horizontal and
#             inclined opaque walls); "old", construction after 2006 and
#             Y_IE > 0.30; "none";
#           - class A2-A4 and Y_IE > 0.20, only without a source that
#             explains the class (source_explains());
#           - Y_IE missing or infinite;
#           - 0 < Y_IE < 0.008 in classes B-G (lower limit on a physical
#             basis indicated by the energy assessor).
# Notes   : Y_IE equal to zero is in W10_S1 (from 15/01/2016) and W23_S2
#           (before); A_sol equal to zero is in W3_S1.
# Output  : integer 0/1 per EPC.
# ==============================================================
check_yie_consistency_rev <- function(data, ims = ims_province_lombardia, rule3 = c("law", "old", "none")) {
  rule3 <- match.arg(rule3)
  y  <- num_val(data$y_ie)
  cl <- lab_txt(data$classe_energetica)
  an <- num_val(data$anno_costruzione_num)
  nc <- lab_txt(data$nuova_costruzione) == "Yes"
  ex <- source_explains(data)
  im <- unname(ims[prov_istat(data$cod_ape)])
  summer <- !is.na(im) & im >= 290 & lab_txt(data$zona_climatica) != "F"
  r1 <- !is.na(y) & y > 1
  r2 <- !is.na(y) & !is.na(an) & an >= 2016 & y > 0.18 & summer
  r3 <- switch(rule3,
               law  = !is.na(y) & !is.na(an) & an >= 2009 & an <= 2015 & y > 0.20 & summer,
               old  = !is.na(y) & !is.na(an) & an > 2006 & y > 0.30,
               none = rep(FALSE, length(y)))
  r4 <- !is.na(y) & nc & y > 0.20 & summer
  r5 <- !is.na(y) & cl %in% c("A2", "A3", "A4") & y > 0.20 & !ex
  r6 <- is.na(y) | is.infinite(y)
  low <- !is.na(y) & y > 0 & y < 0.008 & cl %in% c("B", "C", "D", "E", "F", "G")
  return(as.integer(r1 | r2 | r3 | r4 | r5 | r6 | low))
}

# ==============================================================
# Function: step2_warn_new_building()
# Purpose : W11_S2, new construction with construction year from 2016
#           (DDUO 2456/2017, point 6.14 c).
# Rules   : 1. renewable share below 50% (heating + DHW + cooling, or DHW
#              alone); left out: heating and DHW fully from district
#              heating, units with a generator above 35 kW (centralized
#              plant);
#           2. no electric plant from renewable sources (no photovoltaic
#              or wind in the list, no photovoltaic or wind production;
#              point 6.14 c iii); left out: both fields of the list full.
#           One point per rule.
# Output  : integer count per EPC.
# ==============================================================
step2_warn_new_building <- function(data) {
  z0 <- function(v) {
    x <- num_val(data[[v]])
    x[is.na(x)] <- 0
    return(x)
  }
  nc  <- lab_txt(data$nuova_costruzione) == "Yes"
  yr  <- num_val(data$anno_costruzione_num)
  rec <- nc & !is.na(yr) & yr >= 2016
  r1  <- lab_txt(data$pfr_tipo_impianto_1)
  r2  <- lab_txt(data$pfr_tipo_impianto_2)
  el  <- r1 == "Fotovoltaico" | r2 == "Fotovoltaico" | grepl("olic", r1) | grepl("olic", r2) |
         z0("cons_Fotovolt") > 0 | z0("cons_Eolico") > 0
  no_fv <- rec & !el & !(r1 != "" & r2 != "")
  w_r <- z0("pa_epren")
  w_n <- z0("pa_epnren")
  h_r <- z0("ci_epren")
  h_n <- z0("ci_epnren")
  c_r <- z0("ce_epren")
  c_n <- z0("ce_epnren")
  q_w <- ifelse(w_r + w_n > 0, w_r / (w_r + w_n), NA)
  q_3 <- ifelse(w_r + w_n + h_r + h_n + c_r + c_n > 0, (w_r + h_r + c_r) / (w_r + w_n + h_r + h_n + c_r + c_n), NA)
  t1 <- lab_txt(data$ci_tipo_impianto_1)
  t2 <- lab_txt(data$ci_tipo_impianto_2)
  ta <- lab_txt(data$pa_tipo_impianto)
  tlr_tot <- (t1 == "Teleriscaldamento" & t2 %in% c("", "Teleriscaldamento")) & ta == "Teleriscaldamento"
  ie <- lab_txt(data$intero_edificio) == "Yes"
  gu <- lab_txt(data$gruppo_unita_immobiliari) == "Yes"
  p1 <- num_val(data$ci_potenza_nominale_1)
  p2 <- num_val(data$ci_potenza_nominale_2)
  pa <- num_val(data$pa_potenza_nominale)
  centr <- !(ie | gu) & ((!is.na(p1) & p1 > 35) | (!is.na(p2) & p2 > 35) | (!is.na(pa) & pa > 35))
  quota <- rec & ((!is.na(q_3) & q_3 < 0.5) | (!is.na(q_w) & q_w < 0.5)) & !tlr_tot & !centr
  return(as.integer(quota) + as.integer(no_fv))
}

# ==============================================================
# Function: step2_warn_interventions()
# Purpose : W12_S2, recommended interventions (DM 26/06/2015, Linee
#           guida, Appendice B; DDUO 2456/2017, point 12.14), one point per
#           element not conforming.
# Rules   : - section without interventions (exempt: classes A3-A4 and,
#             from 04/01/2020, new constructions and major renovations);
#           - building without heating plant (simulated as absent) and no
#             single intervention on the opaque or transparent envelope,
#             from 21/10/2015 (FAQ MISE 14), with the same exemptions;
#           - each intervention with reachable EP zero, payback time zero
#             or reachable EP not better than the present one;
#           - set of interventions: cumulative without single
#             interventions; with one single intervention, cumulative and
#             single EP compared on both sides (difference above 0.05
#             kWh/m2, to ignore small decimal differences) only when both
#             are different from zero; cumulative missing with two or more
#             single interventions;
#           - set of interventions also when, with two
#             or more single interventions all with reachable EP above zero
#             and below the present EP, the cumulative (above zero and
#             below the present EP) is worse than the best single
#             intervention by more than 0.05 kWh/m2: the cumulative is the
#             result of all the interventions together (DM 26/06/2015,
#             Linee guida, Appendice B; Manuale CENED+2, Modulo F, F|8).
# Output  : integer count per EPC.
# ==============================================================
step2_warn_interventions <- function(data) {
  n   <- nrow(data)
  fil <- sapply(1:7, function(k) lab_txt(data[[paste0("ds_tipo_intervento_", k)]]) != "")
  trr <- sapply(1:7, function(k) num_val(data[[paste0("nm_tempo_ritorno_investim_", k)]]))
  epr <- sapply(1:7, function(k) num_val(data[[paste0("nm_ep_gl_nren_raggiung_", k)]]))
  ep  <- num_val(data$ep_gl_nren)
  cl  <- lab_txt(data$classe_energetica)
  d_ins  <- ins_date(data)
  a34    <- cl %in% c("A3", "A4")
  nc_ri  <- lab_txt(data$nuova_costruzione) == "Yes" | lab_txt(data$ristrutturazione_importante) == "Yes"
  exempt <- a34 | (nc_ri & !is.na(d_ins) & d_ins >= w12_exempt_from)
  ns  <- rowSums(fil[, 1:6])
  cum <- fil[, 7]
  k1  <- max.col(cbind(fil[, 1:6], TRUE), ties.method = "first")
  k1[k1 == 7] <- 1L
  ep1 <- epr[cbind(seq_len(n), k1)]
  ep7 <- epr[, 7]
  m_e0 <- fil & !is.na(epr) & epr == 0
  m_t0 <- fil & !is.na(trr) & trr == 0
  m_nm <- fil & !is.na(epr) & epr > 0 & epr >= ep
  absent_sec   <- as.integer(rowSums(fil) == 0 & !exempt)
  no_plant_env <- as.integer(heating_simulated(data) & ns >= 1 & !(fil[, 1] | fil[, 2]) & !exempt &
                             !is.na(d_ins) & d_ins >= w12_no_plant_from)
  n_int <- as.integer(rowSums(m_e0 | m_t0 | m_nm, na.rm = TRUE))
  comp  <- cum & ns == 1 & !is.na(ep7) & !is.na(ep1) & ep7 != 0 & ep1 != 0
  # Cumulative worse than the best single intervention
  es <- epr[, 1:6]
  es[!fil[, 1:6]] <- NA
  all_imp   <- rowSums(fil[, 1:6] & !is.na(epr[, 1:6]) & epr[, 1:6] > 0 & !is.na(ep) & epr[, 1:6] < ep) == ns
  best      <- do.call(pmin, c(lapply(1:6, function(k) es[, k]), na.rm = TRUE))
  cum_worse <- cum & ns >= 2 & all_imp & !is.na(best) & !is.na(ep7) & ep7 > 0 & !is.na(ep) & ep7 < ep &
               ep7 > best + 0.05
  set_int <- as.integer((cum & ns == 0) | (comp & (ep7 < ep1 - 0.05 | ep7 > ep1 + 0.05)) | (!cum & ns >= 2) | cum_worse)
  return(absent_sec + no_plant_env + n_int + set_int)
}

# ==============================================================
# Function: step2_warn_sw_yie_zero()
# Purpose : W23_S2, software anomaly: Y_IE equal to zero
#           in the EPCs deposited before CENED+2 version 1.1.0
#           (15/01/2016), which makes the NZEB section with Y_IE
#           definitive (46-70% of the EPCs of each day). One point per EPC.
# Output  : integer 0/1 per EPC.
# ==============================================================
step2_warn_sw_yie_zero <- function(data) {
  y     <- num_val(data$y_ie)
  d_ins <- ins_date(data)
  return(as.integer(!is.na(y) & y == 0 & !is.na(d_ins) & d_ins < cened_v1_1_0))
}

# ==============================================================
# Function: sw_factor_cons()
# Purpose : Rule of W24_S2 and of the exclusion in
#           W4l_S1. TRUE for the EPCs deposited before CENED+2 version
#           1.1.6 (17/10/2016): before this version EP and consumptions
#           often do not add up (W4l_S1 on 5-8% of the EPCs of each
#           month, 0.1% after). Not documented in the release notes.
# Output  : logical per EPC.
# ==============================================================
sw_factor_cons <- function(data) {
  d_ins <- ins_date(data)
  return(!is.na(d_ins) & d_ins < cened_v1_1_6)
}

# ==============================================================
# Function: step2_rec_unit_one()
# Purpose : W30_S2, recurrence outside Wtot: a unit
#           (neither whole building nor group of units) that declares one
#           unit in the building (frequent error documented by Regione
#           Friuli Venezia Giulia, «Errore frequente negli APE: oggetto
#           dell'attestato/numero unita' immobiliari», 29/05/2025). The
#           coherence at 35 kW of W8_S1 is a subset.
# Output  : integer 0/1 per EPC.
# ==============================================================
step2_rec_unit_one <- function(data) {
  ie <- lab_txt(data$intero_edificio) == "Yes"
  gu <- lab_txt(data$gruppo_unita_immobiliari) == "Yes"
  nu <- num_val(data$numero_unita_immobiliari)
  return(as.integer(!ie & !gu & !is.na(nu) & nu == 1))
}

# ==============================================================
# Function: step2_rec_grid_zero()
# Purpose : W31_S2, recurrence outside Wtot (flagged by the energy
#           assessor in the blind evaluation): grid electricity zero or
#           missing, no photovoltaic (in the list or as self-consumption),
#           no service declaring an electric carrier with missing
#           electricity (those cases are in W7_S2), at least one real
#           plant (with simulated plants only, zero is right).
# Output  : integer 0/1 per EPC.
# ==============================================================
step2_rec_grid_zero <- function(data, vett_vars) {
  bad <- function(v) {
    x <- num_val(data[[v]])
    return(is.na(x) | x <= 0)
  }
  att <- rep(FALSE, nrow(data))
  for (v in vett_vars) {
    car <- norm_vettore(data[[v]])
    tv  <- sub("vettore_energetico", "tipo_impianto", v)
    pl  <- rep("assente", nrow(data))
    if (grepl("^pfr_", v) && tv %in% names(data)) pl <- norm_tipo_impianto(data[[tv]])
    att <- att | (!(pl %in% c("fotovoltaico", "solare termico")) & car == "energia_elettrica")
  }
  e7   <- att & bad("cons_EnergElettr") & bad("cons_Fotovolt")
  el   <- num_val(data$cons_EnergElettr)
  zero <- is.na(el) | el == 0
  pv   <- lab_txt(data$pfr_tipo_impianto_1) == "Fotovoltaico" | lab_txt(data$pfr_tipo_impianto_2) == "Fotovoltaico" |
          (!is.na(num_val(data$cons_Fotovolt)) & num_val(data$cons_Fotovolt) > 0)
  hs   <- heating_simulated(data)
  ds   <- dhw_simulated(data)
  ci_r <- !hs & (norm_tipo_impianto(data$ci_tipo_impianto_1) != "assente" |
                 norm_tipo_impianto(data$ci_tipo_impianto_2) != "assente")
  pa_r <- !ds & norm_tipo_impianto(data$pa_tipo_impianto) != "assente"
  ce_r <- norm_tipo_impianto(data$ce_tipo_impianto_1) != "assente" |
          norm_tipo_impianto(data$ce_tipo_impianto_2) != "assente"
  return(as.integer(zero & !pv & !e7 & (ci_r | pa_r | ce_r)))
}
