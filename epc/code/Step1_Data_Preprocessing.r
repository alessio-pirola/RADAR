# =====================================================================
# Energy Performance Certificate (EPC) - Data Cleaning and Processing
# =====================================================================
rm(list = ls())
graphics.off()

# ---------------------------------------------------------------------
# Load required libraries
# ---------------------------------------------------------------------
library(this.path)
library(haven)
library(bit64)
library(stringr)
library(lubridate)
library(forcats)
library(fst)
library(data.table)
library(dplyr)

# ---------------------------------------------------------------------
# Set working directory
# ---------------------------------------------------------------------
setwd(this.dir())

# ---------------------------------------------------------------------
# Define input and output file paths
# ---------------------------------------------------------------------
input_file_csv  <- "./Data/20250623_CENED_2_Georef.csv"
input_file_fst  <- "./Data/Step1_data_raw.fst"
output_file_fst <- "./Data/Step1_data_clean.fst"
output_file_csv <- "./Data/Step1_data_clean.csv"
output_file_dta <- "./Data/Step1_data_clean.dta"


# =====================================================================
# 1. Data Import
# =====================================================================

# If the .fst file already exists, load it; otherwise, import from .csv and save as .fst
if (file.exists(input_file_fst)) {
  message("Loading data from .fst file")
  dts <- read_fst(input_file_fst, as.data.table = FALSE)
} else {
  message("The .fst file was not found: importing from .csv and saving as .fst")
  dts <- fread(input_file_csv, sep = ",", showProgress = TRUE, 
               colClasses = list(character = "cod_ape"), nThread = 12)
  write_fst(dts, input_file_fst, compress = 50)
}
cat(sprintf("Number of observations in the original dataset: %s\n", nrow(dts)))


# =====================================================================
# 2. Variable Transformation
# =====================================================================

# ---------------------------------------------------------------------
# Convert string boolean variables ("true"/"false") into factors ("Yes"/"No")
# ---------------------------------------------------------------------
bool_vars <- c(
  "residenziale","unita_immobiliare","gruppo_unita_immobiliari",
  "nuova_costruzione","passaggio_proprieta","locazione","ristrutturazione_importante",
  "riqualificazione_energetica","climatizzazione_invernale","climatizzazione_estiva",
  "ventilazione_meccanica","prod_acqua_calda_sanitaria","illuminazione",
  "trasporto_persone_cose","intero_edificio","non_residenziale","proprieta_pubblica",
  "uso_pubblico","oggetto_altro"
)

epc_dt <- dts %>%
  mutate(
    across(all_of(bool_vars), ~ case_when(
      . == "true"  ~ 1L,
      . == "false" ~ 0L,
      TRUE         ~ suppressWarnings(as.integer(.))
    ))
  ) %>%
  mutate(
    across(all_of(bool_vars), ~ factor(.x, levels = c(0, 1), labels = c("No", "Yes")))
  )
# lapply(bool_vars, \(x) table(epc_dt[, x]))

# ---------------------------------------------------------------------
# Convert EPC submission date to Date and derive year
# ---------------------------------------------------------------------
epc_dt <- epc_dt %>%
  mutate(
    data_ins = suppressWarnings(dmy(data_ins)),
    year_ins = year(data_ins)
  ) %>%
  relocate(year_ins, .after = data_ins)
# str(epc_dt$data_ins) 
# table(epc_dt$year_ins)


# ---------------------------------------------------------------------
# Construction year: value fixes, numeric year and seven periods
# ---------------------------------------------------------------------
fix_map <- c(
  "54"="1954", "78"="1978", "82"="1982", "85"="1985", "90"="1990", "91"="1991",
  "194"="1940", "197"="1970", "200"="2000", "205"="2005", "208"="2008",
  "600"="1600", "741"="1741",
  "19770"="1977", "20008"="2008", "20158"="2018",
  "2030"="1930", "2044"="1944", "2050"="1950", "2060"="1960",
  "2065"="1965", "2068"="1968", "2070"="1970", "2075"="1975",
  "2076"="1976", "2077"="1977", "2080"="1980", "2084"="1984",
  "2088"="1988", "2099"="1999", "2100"="2000", "2104"="2004",
  "2106"="2006", "2109"="2009",
  "2190"="1990", "2192"="1992", "2193"="1993", "2194"="1994",
  "2196"="1996", "2197"="1997", "2198"="1998", "2199"="1999",
  "2201"="2001", "2205"="2005", "2206"="2006",
  "2950"="1950", "2967"="1967",
  "Prima del 1930"="1920",
  "1930-1945"="1937.5",
  "1946-1960"="1953",
  "1961-1976"="1968.5",
  "1977-1992"="1984.5",
  "1993-2006"="1999.5",
  "Dopo il 2006"="2010"
)

epc_dt <- epc_dt %>%
  mutate(
    anno_costruzione_num = suppressWarnings(
      as.numeric(recode(anno_costruzione, !!!fix_map, .default = anno_costruzione))
    ),
    AnnoCostruzione = case_when(
      anno_costruzione == "Prima del 1930" ~ "Before 1930",
      anno_costruzione == "1930-1945"      ~ "1930-1945",
      anno_costruzione == "1946-1960"      ~ "1946-1960",
      anno_costruzione == "1961-1976"      ~ "1961-1976",
      anno_costruzione == "1977-1992"      ~ "1977-1992",
      anno_costruzione == "1993-2006"      ~ "1993-2006",
      anno_costruzione == "Dopo il 2006"   ~ "After 2006",
      anno_costruzione_num < 1930           ~ "Before 1930",
      anno_costruzione_num <= 1945          ~ "1930-1945",
      anno_costruzione_num <= 1960          ~ "1946-1960",
      anno_costruzione_num <= 1976          ~ "1961-1976",
      anno_costruzione_num <= 1992          ~ "1977-1992",
      anno_costruzione_num <= 2006          ~ "1993-2006",
      anno_costruzione_num > 2006           ~ "After 2006"
    ),
    AnnoCostruzione = factor(
      AnnoCostruzione,
      levels = c("Before 1930", "1930-1945", "1946-1960", "1961-1976",
                 "1977-1992", "1993-2006", "After 2006")
    )
  ) %>%
  relocate(anno_costruzione_num, AnnoCostruzione, .after = anno_costruzione)

# with(epc_dt, table(anno_costruzione, AnnoCostruzione, useNA = "always"))


# =====================================================================
# 3. Data Filtering
# =====================================================================

# ---------------------------------------------------------------------
# Filter #1: keep only E.1(1) residential dwellings
# ---------------------------------------------------------------------
epc_dt <- epc_dt %>%
  filter(classificazione_dpr %in% c("E.1 (1)", "E.1(1)")) %>%
  filter(residenziale == "Yes")

cat(sprintf("Number of observations in the EPC dataset: %s\n", nrow(epc_dt)))

# ---------------------------------------------------------------------
# Filter #2: minimum heated surface per dwelling (>= 25 m²)
# ---------------------------------------------------------------------
epc_dt <- epc_dt %>%
  mutate(
    ss = if_else(
      intero_edificio == "Yes",
      superf_utile_riscaldata / pmax(numero_unita_immobiliari, 1, na.rm = TRUE),
      superf_utile_riscaldata
    )
  ) %>%
  filter(is.na(ss) | ss >= 25) %>%
  select(-ss)

cat(sprintf("Number of observations in the EPC dataset: %s\n", nrow(epc_dt)))

# ---------------------------------------------------------------------
# Filter #3: keep only the latest EPC per dwelling (by comune/indirizzo/piano)
# ---------------------------------------------------------------------
library(data.table)
setDT(epc_dt)
epc_dt <- epc_dt[order(comune, indirizzo, piano, -year_ins)][, .SD[1], by = .(comune, indirizzo, piano)]
epc_dt <- as.data.frame(epc_dt)

cat(sprintf("Number of observations in the EPC dataset: %s\n", nrow(epc_dt)))


# =====================================================================
# 4. Additional Variable Transformation
# =====================================================================

# ---------------------------------------------------------------------
# Extract from y: energy class and EPgl,nren for comparable new buildings
# ---------------------------------------------------------------------
epc_dt <- epc_dt %>%
  mutate(
    y = str_squish(y),
    y_classe_energetica = str_trim(str_sub(y, start = 1, end = str_locate(y, " ")[, 1] - 1)),
    y_classe_energetica = factor(
      y_classe_energetica,
      levels = c("A4","A3","A2","A1","B","C","D","E","F","G"),
      ordered = TRUE
    ),
    y_ep_gl_nren = str_trim(str_sub(y, start = str_locate(y, " ")[, 1] + 1, end = nchar(y))),
    y_ep_gl_nren = str_match(y_ep_gl_nren, "\\(([^)]+)\\)")[, 2],
    y_ep_gl_nren = str_replace(y_ep_gl_nren, ",", "."),
    y_ep_gl_nren = suppressWarnings(as.numeric(y_ep_gl_nren))
  ) %>%
  relocate(y_classe_energetica, y_ep_gl_nren, .after = anno_costruzione)
# table(epc_dt$y_classe_energetica)
# hist(log10(epc_dt$y_ep_gl_nren), breaks=50)

# ---------------------------------------------------------------------
# ren1 ... ren7: indicator variables for recommended interventions
# ---------------------------------------------------------------------
ny <- c("No","Sì")
for (k in 1:7) {
  var_src <- paste0("ds_tipo_intervento_", k)
  var_new <- paste0("ren", k)
  epc_dt <- epc_dt %>%
    mutate(!!var_new := if_else(!is.na(.data[[var_src]]) & .data[[var_src]] != "", 1L, 0L)) %>%
    relocate(!!var_new, .after = !!var_src)
}
# lapply(1:7, \(k) table(epc_dt[, paste0("ren",k)]))

# ---------------------------------------------------------------------
# oggetto_attestato: object of the EPC (single unit, whole building or
# group of units), from the three Yes/No indicators. Each label is tied to
# its own combination of the three indicators, so it does not depend on
# the order of the levels of fct_cross(), which changed with forcats 1.0.1.
# Order of the levels: single unit, whole building, group. Steps 5 and 7
# create the dummy columns in the order of the levels
# (fastDummies::dummy_cols()):
# - Step 5 keeps one column per level; with the same seed, each XGBoost
#   tree uses the columns in the same random positions (colsample_bytree),
#   so another order of the levels changes W6_S3 and W7_S3;
# - Step 7 drops the first level, used as reference
#   (remove_first_dummy = TRUE).
# ---------------------------------------------------------------------
epc_dt <- epc_dt %>%
  mutate(
    oggetto_attestato = case_when(
      unita_immobiliare == "Yes" & intero_edificio == "No" & gruppo_unita_immobiliari == "No" ~ "Unità Immob",
      unita_immobiliare == "No" & intero_edificio == "Yes" & gruppo_unita_immobiliari == "No" ~ "Intero Edificio",
      unita_immobiliare == "No" & intero_edificio == "No" & gruppo_unita_immobiliari == "Yes" ~ "Grp Unità Immob"
    ),
    oggetto_attestato = factor(oggetto_attestato,
                               levels = c("Unità Immob", "Intero Edificio", "Grp Unità Immob"))
  ) %>%
  relocate(oggetto_attestato, .after = unita_immobiliare)
# table(epc_dt$oggetto_attestato)

# ---------------------------------------------------------------------
# pi and pe: convert to ordered factors (Green < Yellow < Red)
# ---------------------------------------------------------------------
levs <- c("Green","Yellow","Red")
epc_dt <- epc_dt %>%
  mutate(
    across(c(pi, pe), ~ factor(str_trim(.x), levels=str_to_lower(levs), labels=levs, ordered=TRUE))
  )
# table(epc_dt$pi)
# table(epc_dt$pe)

# ---------------------------------------------------------------------
# Energy class (classe_energetica): convert to ordered factor
# ---------------------------------------------------------------------
epc_dt <- epc_dt %>%
  mutate(
    classe_energetica = factor(
      classe_energetica,
      levels = c("A4","A3","A2","A1","B","C","D","E","F","G"),
      ordered = TRUE
    )
  )
# table(epc_dt$classe_energetica)

# ---------------------------------------------------------------------
# Heating system type: convert to factors
# ---------------------------------------------------------------------
epc_dt <- epc_dt %>%
  mutate(
    across(c(ci_tipo_impianto_1, ci_tipo_impianto_2), ~ factor(.x))
  )
# str(epc_dt[, c("ci_tipo_impianto_1","ci_tipo_impianto_2")])

# ---------------------------------------------------------------------
# Rename variables related to energy consumption, surfaces, and volumes
# ---------------------------------------------------------------------
rename_map <- c(
  cons_EnergElettr = "consumi_energia_elettrica",
  cons_GasNatur    = "consumi_gas_naturale",
  cons_GPL         = "consumi_gpl",
  cons_Gasolio     = "consumi_gasolio",
  cons_Carbone     = "consumi_carbone",
  cons_BioSolide   = "consumi_biomasse_solide",
  cons_BioGassose  = "consumi_biomasse_gassose",
  cons_BioLiquide  = "consumi_biomasse_liquide",
  cons_Fotovolt    = "consumi_solare_fotovoltaico",
  cons_SolTermico  = "consumi_solare_termico",
  cons_TeleRisc    = "consumi_teleriscaldamento",
  cons_TeleRaff    = "consumi_teleraffrescamento",
  cons_Eolico      = "consumi_eolico",
  cons_Altro       = "consumi_altro",
  SupUtileRisc     = "superf_utile_riscaldata",
  SupUtileRaff     = "superf_utile_raffrescata",
  SupDisperd       = "superficie_disperdente",
  VolLordoRisc     = "volume_lordo_riscaldato",
  VolLordoRaff     = "volume_lordo_raffrescato"
)

epc_dt <- epc_dt %>%
  rename_with(
    ~ names(rename_map)[match(.x, rename_map)],
    .cols = all_of(unname(rename_map))
  )
# names(epc_dt)

# ---------------------------------------------------------------------
# Convert "zona_climatica" into a factor
# ---------------------------------------------------------------------
epc_dt <- epc_dt %>%
  mutate(zona_climatica = factor(zona_climatica))
# str(epc_dt$zona_climatica)

# ---------------------------------------------------------------------
# Discretize rapporto_sv (surface-to-volume ratio) into labeled categories
# ---------------------------------------------------------------------
cut_rs <- function(x) {
  var_cat <- case_when(
    !is.na(x) & x >= 0      & x <= 0      ~ 0L,  # Critical low
    !is.na(x) & x > 0       & x <= 0.15   ~ 1L,  # Alert low
    !is.na(x) & x > 0.15001 & x <= 1.2    ~ 2L,  # OK
    !is.na(x) & x > 1.2001  & x <= 2      ~ 3L,  # Warning
    !is.na(x) & x > 2.001   & x <= 5      ~ 4L,  # Alert high
    !is.na(x) & x > 5.0001                ~ 5L,  # Critical high
    TRUE ~ NA_integer_
  )
  factor(
    var_cat, levels = 0:5,
    labels = c("Critical low","Alert low","OK","Warning","Alert high","Critical high")
  )
}

epc_dt <- epc_dt %>%
  mutate(
    rapporto_sv     = suppressWarnings(as.numeric(rapporto_sv)),
    rapporto_sv_cat = cut_rs(rapporto_sv)
  ) %>%
  relocate(rapporto_sv_cat, .after = rapporto_sv)
# table(epc_dt$rapporto_sv_cat)

# ---------------------------------------------------------------------
# Categorize y_ie transmittance by climatic zone
# ---------------------------------------------------------------------
catE <- function(y_ie) {
  var_cat <- case_when(
    y_ie <= 0                        ~ 0L,
    y_ie > 0      & y_ie <= 0.07999  ~ 1L,  # Ottimo
    y_ie >= 0.08  & y_ie <= 0.15     ~ 2L,  # Buono
    y_ie > 0.150001 & y_ie <= 0.30   ~ 3L,  # Medio
    y_ie > 0.3000001 & y_ie <= 0.50  ~ 4L,  # Scadente
    y_ie > 0.50001                   ~ 5L,  # Anomalia?
    TRUE ~ NA_integer_
  )
  factor(
    var_cat, levels = 0:5,
    labels = c("Negativo?","Ottimo","Buono","Medio","Scadente","Anomalia?")
  )
}

catF <- function(y_ie) {
  var_cat <- case_when(
    y_ie <= 0                        ~ 0L,
    y_ie > 0      & y_ie <= 0.06999  ~ 1L,  # Ottimo
    y_ie >= 0.07  & y_ie <= 0.14     ~ 2L,  # Buono
    y_ie > 0.140001 & y_ie <= 0.28   ~ 3L,  # Medio
    y_ie > 0.2800001 & y_ie <= 0.45  ~ 4L,  # Scadente
    y_ie > 0.450001                  ~ 5L,  # Anomalia?
    TRUE ~ NA_integer_
  )
  factor(
    var_cat, levels = 0:5,
    labels = c("Negativo?","Ottimo","Buono","Medio","Scadente","Anomalia?")
  )
}

epc_dt <- epc_dt %>%
  mutate(
    y_ie     = suppressWarnings(as.numeric(y_ie)),
    y_ie_catE = if_else(zona_climatica == "E", as.character(catE(y_ie)), NA_character_),
    y_ie_catF = if_else(zona_climatica == "F", as.character(catF(y_ie)), NA_character_),
    y_ie_cat  = coalesce(y_ie_catE, y_ie_catF),
    y_ie_cat  = factor(
      y_ie_cat,
      levels = c("Negativo?","Ottimo","Buono","Medio","Scadente","Anomalia?")
    )
  ) %>%
  select(-y_ie_catE, -y_ie_catF) %>%
  relocate(y_ie_cat, .after = y_ie)
# table(epc_dt$y_ie_cat, epc_dt$zona_climatica)

# ---------------------------------------------------------------------
# Recode "vettore_energetico": normalize all strings starting with "elettricit"
# ---------------------------------------------------------------------
epc_dt <- epc_dt %>%
  mutate(
    vettore_energetico = ifelse(
      grepl("^elettricit", vettore_energetico, ignore.case = TRUE),
      "elettricità",
      vettore_energetico
    )
  )
# table(epc_dt$vettore_energetico)


# =====================================================================
# 5. Export Cleaned Dataset
# =====================================================================
epc_clean <- collect(epc_dt)
rm(epc_dt)
gc()

write_fst(x = epc_clean, path = output_file_fst, compress = 50)
fwrite(x = epc_clean, file = output_file_csv, sep = ",", showProgress = TRUE, compress = "none")
write_dta(data = epc_clean, path = output_file_dta)

cat(sprintf("Number of observations in the final EPC dataset: %s\n", nrow(epc_clean)))
