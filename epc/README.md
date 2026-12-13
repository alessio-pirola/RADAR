# A multi-stage data quality management system for Energy Performance Certificates using statistical and machine learning methods

**Technical guide to the checks** · December 2026

Marco Sandri<sup>1</sup>, Alessio Pirola<sup>2</sup>, Paola Zuccolotto<sup>2</sup>

<sup>1</sup> Big & Open Data Innovation Laboratory, University of Brescia, C.da S. Chiara 50, 25122 Brescia, Italy  
<sup>2</sup> Department of Economics and Management, University of Brescia, C.da S. Chiara 50, 25122 Brescia, Italy  

This technical guide updates the discussion paper by Sandri, Pirola and Zuccolotto (2025), [A multi-stage data quality management system for Energy Performance Certificates using statistical and machine learning methods](https://grins.it/sites/default/files/2025-12/a_multi_stage_data_quality_management_system__for_energy_performance_certificates__using_statistical_and_machine_learning_methods.pdf), GRINS Discussion Paper DP 70/2025. It is a working document: it describes the checks currently implemented in the code and will be updated as the checks evolve.

*The research is funded by the European Union - Next Generation EU, in the framework of the GRINS - Growing Resilient, Inclusive and Sustainable Project (GRINS PE00000018 CUP D73C24000400001). The views and opinions expressed are solely those of the authors and do not necessarily reflect those of the European Union and the European Union cannot be held responsible for them.*

## 1. Introduction

Data quality is a critical prerequisite for the effective use of Energy Performance Certificates (EPCs), called Attestati di Prestazione Energetica (APE) in Italian regulations, for research purposes, monitoring activities, and policy evaluation. Large administrative EPC datasets often exhibit heterogeneous quality, with potential inaccuracies or inconsistencies that may compromise subsequent analyses.

To address this issue, we introduce a data quality control framework designed to evaluate the reliability of each certificate through a comprehensive set of checks applied at the individual-record level. The outcome of this process is a global penalty index that quantifies the extent of detected issues: higher values denote poorer data quality. This approach offers a systematic and reproducible way to summarize data reliability and to support the identification of certificates that warrant correction or additional review.

Within the proposed framework, we distinguish between two broad families of data quality checks. The first group consists of deterministic, rule-based validation checks, which rely on explicit logical constraints derived from the regulatory definition of EPCs and from basic physical relationships. These checks verify that required fields are present, that reported values lie within admissible domains, and that predefined relationships between fields are exactly satisfied. The second group comprises statistical, data-driven diagnostics, which assess the plausibility of the reported information in relation to the empirical distributions and multivariate patterns observed in the dataset. These diagnostics are designed to flag records that are formally admissible according to the deterministic rules but appear highly atypical or improbable, and are therefore at increased risk of measurement, coding, or transcription errors. Taken together, deterministic and statistical checks provide complementary perspectives on data quality, enabling a more comprehensive characterization of potential issues at the level of each individual certificate.

Within both the deterministic and statistical components, we distinguish between univariable and multivariable checks. Univariable checks focus on individual fields, such as detecting values outside admissible ranges or identifying unusually extreme observations relative to the empirical distribution. Multivariable checks evaluate the joint coherence of two or more variables, for example verifying mutually exclusive categories that should admit only one valid option, or detecting atypical combinations that deviate from expected multivariate patterns.

The underlying rationale of the proposed system is to examine each certificate through multiple complementary perspectives, enabling the detection of a wide range of data quality issues. Simple rule-based checks are designed to capture explicit inconsistencies—such as violated logical constraints or values falling outside admissible domains—that typically signal coding errors or clearly implausible entries. In parallel, both univariable and multivariable statistical diagnostics are used to identify more subtle anomalies that cannot be revealed through logical rules alone. These include values that are individually plausible but highly atypical in the context of the empirical distribution, as well as combinations of fields that deviate from expected multivariate patterns. By integrating these different layers of validation, the framework is capable of identifying issues that span from straightforward incongruities to complex, hard-to-detect anomalies arising from the joint behavior of multiple fields.

It is important to emphasize that the resulting penalty score does not represent a deterministic measure of data quality. Because the framework combines rule-based validations with statistical diagnostics, the score should be interpreted as an indicator of the *likelihood* that a certificate may contain inaccuracies, rather than a definitive classification of records as valid or invalid. Deterministic checks contribute directly to the score by flagging explicit inconsistencies, whereas statistical checks reflect deviations from empirical patterns that may arise from genuine heterogeneity as well as from potential errors. As a consequence, higher scores identify certificates that warrant closer examination, but they do not imply that the underlying data are necessarily incorrect. The penalty score therefore functions as a screening tool that prioritizes potentially problematic records and supports more informed decisions on data cleaning, verification, or subsequent exclusion.

The checks are based on documentary sources, namely the national and regional regulations and the user manual and release notes of CENED+2, the certification software of the Lombardy Region. A few thresholds without a documentary source were set with an energy assessor, and are indicated as such in the text. For some thresholds the code offers alternative options, described with the corresponding checks: the S/V limits of `W3_S1`, the limits for the boilers of autonomous systems in `W8a_S1` and `W8b_S1`, and the limit for buildings constructed after 2006 in `W10_S2`. The results reported in this guide use the default options.

## 2. EPC Data Cleaning and Processing

The proposed set of R scripts was developed to implement a complete and reproducible data-cleaning workflow for the EPC dataset. Its purpose is to prepare a consistent and well-structured database suitable for subsequent statistical analysis and modeling.

The code is organized into a sequence of clearly defined steps that include data import, transformation, filtering, derivation of key indicators, and final export.

### Data import

The workflow begins by loading the required R packages for data manipulation and file handling, including `fst`, `data.table`, `dplyr`, and `stringr`. The working directory is automatically set to the location of the script, ensuring that relative file paths remain valid across different execution environments. The script then checks whether a pre-processed version of the dataset in `.fst` format is available. If so, it loads this binary file, which enables very fast data access. Otherwise, it imports the original raw data from the .csv file, saves it as `.fst`, and proceeds with the analysis. At this stage, the dataset contains 1,780,577 observations.

### Data transformation

The next phase involves a series of variable transformations designed to harmonize formats and correct inconsistencies in the raw data. Boolean variables originally stored as text values (“true”/“false”) are recoded into binary factors labeled “Yes” and “No.” Dates of EPC submission are converted into proper date objects, and the corresponding year of submission is extracted. The variable describing the year of construction is also carefully cleaned: malformed entries are corrected through a predefined mapping, and all buildings are subsequently grouped into seven historical construction periods ranging from “Before 1930” to “After 2006.”

### Data filtering

After the variables have been harmonized and pre-processed, the dataset is progressively filtered to retain only relevant EPC records.

The first filter selects residential buildings classified as “E.1(1)” under national regulations, excluding other types of structures (variable `classificazione_dpr`). At this stage, the dataset contains 1,506,724 observations.

A second filter removes dwellings with a heated surface smaller than 25 square meters, as such units are considered atypical or unreliable for energy analysis. After this step, the dataset includes 1,477,114 observations.

Finally, in cases where multiple certificates exist for the same dwelling, only the most recent one is retained to ensure that each record corresponds to a unique and up-to-date observation. The resulting dataset comprises 1,114,184 observations.

### Derivation of key indicators

Additional transformations are applied to derive analytical variables. The composite field `y` (classification and non-renewable global energy performance index EP<sub>gl,nren</sub> of comparable newly constructed buildings) is parsed to extract both the official energy class (`y_classe_energetica`, with categories A4–G) and the corresponding non-renewable global performance index (`y_ep_gl_nren`).

Binary indicators are created to capture the presence of up to seven recommended energy-efficiency interventions, and a new variable classifies each EPC according to whether it refers to an individual unit, an entire building, or a group of units (`oggetto_attestato`). Other textual variables, such as the type of heating system or the climatic zone, are recoded into categorical form to facilitate subsequent analyses.

Derived indicators of energy performance and building geometry are also computed. In particular, the ratio between dispersing surface area and gross heated volume is discretized into six ordered categories ranging from “Critical low” to “Critical high”, providing a compact measure of the building’s thermal compactness (`rapporto_sv_cat`). Similarly, the thermal transmittance index is categorized according to the climatic zone, assigning qualitative levels such as “Excellent,” “Good,” or “Poor” based on predefined numerical thresholds (`y_ie_cat`). The variable describing the energy carrier of exported energy is also harmonized, consolidating all variants referring to electricity under a single label.

### Data export

Once all cleaning, filtering, and transformation steps have been completed, the final dataset is saved in three formats:

`.fst` for internal high-speed processing,

`.csv` for interoperability and external sharing, and

`.dta` for compatibility with Stata.

The script concludes by reporting the total number of cleaned observations, confirming the successful execution of the entire workflow.

Overall, this pipeline ensures that the EPC data are internally consistent, free of redundant or unreliable entries, and organized in a form that supports robust statistical and econometric analysis. The structure of the code allows for transparent replication and easy adaptation to future datasets collected under similar schemes.

## 3. Univariate diagnostics

Two definitions are used by several checks of this section and of Section 4: the system groups and the simulated services.

### System groups

The Tukey fences of `W2_S1`, of the checks of the families `W4` and `W5` and of `W9_S1`, and those of `W8a_S1`–`W8g_S1` together with the type of generator, are computed within nine groups of certificates with similar technical systems, rather than on the whole archive, which consists mainly of boilers; in this way, each certificate is compared with certificates that have systems of the same type. The groups (variable `gruppo_impianti`) are defined from the system types reported in the certificate for space heating, domestic hot water and renewable production. The following rules are applied in order, and the first rule that holds assigns the group:

1\. heating is simulated because the system is absent (see below): *Heating absent* (49,040 certificates, 4.4%);

2\. the first heating generator is a heat pump: *Heat pump* (51,722, 4.6%);

3\. the first heating generator is a combustion generator and a heat pump is reported elsewhere (second heating generator, domestic hot water or renewable production): *Boiler and heat pump with PV* if a photovoltaic system is also reported (30,730, 2.8%), otherwise *Boiler and heat pump without PV* (24,009, 2.2%);

4\. combustion generator with a photovoltaic, solar thermal, biomass or wind system: *Boiler with renewables* (53,891, 4.8%);

5\. combustion generator with a water heater for domestic hot water: *Boiler and water heater* (172,210, 15.5%);

6\. combustion generator also for domestic hot water: *Boiler* (646,159, 58.0%);

7\. district heating: *District heating* (51,339, 4.6%);

8\. all other cases, including an empty first heating generator that is not simulated, which is a missing value, and an undersized heating system with an empty second generator: *Other* (35,084, 3.1%).

From version 1.1.9 of CENED+2 (9 January 2018), a system that does not cover the energy demand is reported with the label *Impianto simulato per sottodimensionamento* (system simulated for undersizing). When the undersizing factor exceeds 15%, the demand that the system does not cover (the whole demand, above 75%) is calculated with a natural-gas generator, for heating and domestic hot water, or with an electric chiller, for cooling (CENED+2 user manual, Module F, §F.1): the real generator therefore remains the system of the building. In the groups, these certificates are classified by the real generator. For heating, the second generator takes the place of the first, and the certificate is in *Other* when the second generator is empty (1,006 of the 11,701 certificates with an undersized heating system); for domestic hot water (2,753 certificates), the label counts as a combustion generator, because the simulated generator burns natural gas.

### Simulated services

Space heating and, in the residential sector, domestic hot water are always considered present in the calculation of the energy performance: when one of them is absent, a standard system is simulated, which for both services is a natural-gas generator (DM 26/06/2015, Guidelines for the EPC, §2.1 and Table 1 of §5.1; DDUO 18546/2019, point 16.4 and Table 2). Until 11 May 2021, simulated heating is reported in the data with the system type *impianto simulato in quanto assente* (system simulated because absent). From version 1.1.12 of CENED+2 (12 May 2021), the software simulates the missing services automatically, and the system type and the energy carrier are left empty; some consumption items are left empty as well. For domestic hot water the label never appears, and the field is empty also before that date. An empty field can therefore be either a simulated system or an omitted value.

The two cases are distinguished through the seasonal average efficiency of the service, which in a simulated system is that of the standard system. Heating is treated as simulated when the first heating generator has the label above, or is empty with an efficiency of 0.73; domestic hot water is treated as simulated when its generator has the label, or is empty with an efficiency of 0.57. An empty field with any other efficiency is a missing value. The two values follow from the efficiencies of the standard system (DDUO 18546/2019, Annex B, Tables 7 and 8) and from the non-renewable primary energy factor of natural gas, 1.05: 0.81 × 0.95 / 1.05 = 0.73 for heating and 0.70 × 0.85 / 1.05 = 0.57 for domestic hot water.

A service is also treated as simulated when one of its generators has the label of undersizing described above and, for heating, when the second generator has the label *impianto simulato in quanto assente*; cooling is treated as simulated when one of its generators has either label. For cooling, the standard system is a vapour-compression chiller with an electric motor (DM 26/06/2015, Guidelines for the EPC, Table 1 of §5.1). Heating is simulated in 60,748 certificates (49,047 with an absent and 11,701 with an undersized system), domestic hot water in 49,602 (46,849 and 2,753) and cooling in 844 (all undersized); at least one service is simulated in 65,133 certificates.

In all the checks of this section, the data that the software calculates for a simulated service are not compared with the fences and receive no penalty: the consumption of natural gas when heating or domestic hot water is simulated, because the simulated generator burns natural gas; the consumption of grid electricity when cooling is simulated, because the simulated chiller is electric; and the renewable and non-renewable energy performance indices and the efficiency of the simulated service. A value that the software calculates for a standard system is not entered by the certifier, so that a value outside the fences does not indicate an error in the certificate. CO<sub>2</sub> emissions are a global value of the certificate and are checked also when a service is simulated (`W9_S1`).

### Number of building units (`W1_S1`)

The plausibility of the reported number of building units is assessed through three elementary checks combined into a single warning score.

First, missing values are penalized as their absence indicates incomplete reporting of essential building data that should always be provided. These cases receive a penalty of 1. Second, logically invalid values (i.e., null or negative counts) are treated as severe errors and are assigned a penalty of 2. Third, atypical values are detected using Tukey’s fences applied to a variance-stabilized scale, specifically $`\log_{10}(x + 1)`$. Inner and outer fences are defined as $`Q_{1} \pm 1.5\,\text{IQR}`$ and $`Q_{3} \pm 3\,\text{IQR}`$ respectively, where $`Q_{1}`$, $`Q_{3}`$, and $`\text{IQR}`$ are computed on the transformed series. Observations beyond the inner fences are marked as moderate outliers (penalty 1), while those beyond the outer fences are marked as extreme outliers (penalty 2).

The three components (missingness, invalidity, and outlyingness) are summed to form the composite indicator `W1_S1`. By construction, higher scores indicate greater concern, with null or negative counts and extreme outliers contributing more heavily than simple missing values. The logarithmic transformation controls right-skew and ensures that the outlier detection is not dominated by a few very large buildings while preserving the relative ordering of typical cases.

### Energy consumption (`W2_S1`)

This diagnostic applies to all energy consumption variables (those with the `cons_` prefix). Each variable’s score combines three checks: missing values (penalty 1), negative readings (penalty 2), and outliers identified using Tukey’s fences on $`\log_{10}(x)`$, where *x* is the consumption divided by the heated floor area (`SupUtileRisc`) and the fences are computed within each of the nine system groups. Moderate and extreme outliers are assigned penalties of 1 and 2. Scores are summed across all variables to obtain the composite indicator `W2_S1`. Zero values are treated as valid, reflecting legitimate measurement scenarios, and are excluded from the logarithmic transformation. The transformation mitigates right skew and prevents extreme consumptions from dominating the analysis. Consumption is expressed per square meter, like the energy performance indices of the certificate. A missing value receives no penalty when heating or domestic hot water is simulated and the certificate was submitted on or after 12 May 2021 (CENED+2 version 1.1.12): in these certificates the software leaves some consumption items empty, and the case is recorded by the check `W20_S2` (Section 4). All the 19,133 certificates with at least one empty consumption item fall into this case. The data that the software calculates for a simulated service are not compared with the fences and receive no penalty, even when the item is missing: natural gas when heating or domestic hot water is simulated, and grid electricity when cooling is simulated (see *Simulated services*). The check flags 41,499 certificates.

### Surfaces and volumes (`W3_S1`)

The check is organized by fact rather than by variable, so that the same error is not counted several times (for example, in the heated and in the cooled part of the building). Five facts are checked, each with its own signal:

- size: the heated useful floor area, compared within the type of certified object. Single units, and groups with at most one unit, receive 1 point above 240 m² and 2 points above 393 m²; whole buildings with at most four units receive 1 point above 393 m² and 2 points above 542 m²; whole buildings with five or more units and groups of several units are not checked. The thresholds are 80% of the average gross floor area of the dwellings in the cadastral categories A/1, A/8 and A/9 (302, 491 and 678 m²; Agenzia delle Entrate, Statistiche catastali 2023, Table 9), with the first one set at 240 m², the useful floor area above which a dwelling is classified as luxury (DM 2 August 1969, n. 1072, art. 6);

- height: gross volume divided by useful floor area. On the low side, 1 point below 2.40 m and 2 points below 1.50 m: 2.40 m is the minimum internal height of corridors, bathrooms and storage rooms, against 2.70 m for the other rooms of a dwelling (DM 5 July 1975 of the Ministry of Health, art. 1), and the weighted average height required to make an attic habitable in Lombardy, where the parts of the attic lower than 1.50 m are not counted (Regional Law 12/2005, art. 63, paragraph 6). On the high side, Tukey’s fences on log10 within the construction periods of the CENED+2 software, or on the whole archive when the period is missing. The cooled part, when it differs from the heated part by more than 1% in floor area or volume, is checked with the same limits, and the certificate takes the higher of the two scores;

- surface-to-volume ratio S/V: Tukey’s fences on log10 on the whole archive, and 1 point when S/V is 0. As an alternative, the code offers the fixed range 0.2–1.5 adopted by the Valle d’Aosta Region (Provvedimento dirigenziale 5302 of 12 October 2017);

- A<sub>sol</sub>, the equivalent summer solar area per unit of useful floor area: 1 point below 0.002 or above 0.12, 2 points below 0.0011 or above 0.541, and 1 point when A<sub>sol</sub> is 0. The 1-point thresholds were indicated by the energy assessor; the 2-point thresholds are the 3-IQR limits on the whole archive;

- cooled share: cooled floor area divided by heated floor area, with Tukey’s fences on log10 on both sides, computed among the partially cooled certificates (share below 0.99). Without a cooled floor area there is no cooling and no signal.

In all facts, a missing value receives 1 point and a negative value 2 points. The dispersing surface enters the check through S/V; the cooled floor area and volume have no signals of their own. The check flags 85,177 certificates.

### Energy performance indices and exported energy (`W4_S1`)

This diagnostic includes all variables representing non-renewable global performance indices achievable after recommended interventions, renewable energy performance indices by service, and non-renewable energy performance indices by service. Each variable is checked for negative values (penalty 2) and outliers on $`\log_{10}(x)`$ within each of the nine system groups, with moderate and extreme cases penalized by 1 and 2. The total indicator `W4_S1` is obtained by summing all per-variable penalties. The logarithmic transformation stabilizes variance and prevents very large values from distorting the results. Computing the fences within the system groups prevents certificates with heat pumps or photovoltaic systems, whose indices are low, from falling outside limits determined by an archive that consists mainly of boilers.

`W4_S1` is divided into ten checks, one for each service and one for each part of the certificate that is not a service. The letters identify the same service in the families `W4`, `W5` and `W8`: `W4a_S1` heating, `W4b_S1` domestic hot water, `W4c_S1` cooling, `W4d_S1` ventilation, `W4e_S1` lighting, `W4f_S1` transport of people or goods; `W4h_S1` global indices, `W4i_S1` exported energy, `W4j_S1` indices achievable with the recommended interventions, `W4k_S1` indices of the comparable new building (field `y`). The indices of combined systems and of renewable production, which are always empty, are not checked. The data of simulated services are excluded (see *Simulated services*).

Each fact gives a single signal. The following signals are not counted: the global index flagged in the same direction as the index of a service, because the global index is the sum of the services; the renewable index of a service equal to 24.1% of the non-renewable one, when both are flagged in the same direction, because 0.241 is the ratio between the renewable and non-renewable primary energy factors of grid electricity, 0.47 / 1.95 (DM 26/06/2015, minimum requirements, Annex 1, Table 1); an index equal to a consumption already flagged by `W2_S1` in the same direction; and the index of the whole set of interventions, which repeats intervention 7, when intervention 7 is flagged in the same direction.

`W4a_S1` also flags a useful thermal energy demand for heating, EP<sub>H,nd</sub>, above 1,500 kWh/m² (1 point): for the energy assessor, such a value indicates a completely wrong certificate.

`W4b_S1` has two rules of its own, with Tukey’s fences computed within the corresponding configuration. The first concerns high auxiliary energy: in combustion generators for domestic hot water with a fossil carrier and no renewable source (solar thermal, photovoltaic, heat pump or biomass), the renewable index of domestic hot water comes only from the electricity of the auxiliaries and is checked on the high side; the signal is not counted when the efficiency of domestic hot water is flagged as low by `W5b_S1`, or is below 0.10 in a boiler, nor for the code 0.51 of the software (see `W5_S1`). The second concerns the contribution of solar thermal, that is, the renewable index of domestic hot water divided by the standard demand for domestic hot water (DDUO 2456/2017, Annex H, §5.2 and §5.2.1), checked on both sides in single units and in buildings with one unit; a zero contribution receives 1 point only when a solar thermal consumption is reported, because without consumption the zero is flagged by `W7_S2`. The non-renewable index of domestic hot water has no check of its own, since the efficiency of domestic hot water is checked by `W5b_S1`.

The ten checks flag 84,677 certificates together.

### Consistency between energy performance and consumption (`W4l_S1`)

The non-renewable global energy performance index is the sum of the consumption of each carrier multiplied by its non-renewable primary energy factor (DM 26/06/2015, minimum requirements, Annex 1, Table 1), divided by the heated floor area. This check verifies that the index and the consumption are consistent with each other, not the value of the index, which is checked by `W4h_S1`. For carriers with a fixed factor, the relative deviation \|EP / expected EP − 1\| is checked on the high side with Tukey’s fences on log10, within the nine system groups. For district heating, alone or with grid electricity only, the factor of the table is assumed only when the supplier does not declare a value certified by a third party (ibid., note 4): the factor is therefore derived from the data and checked on both sides, and a factor of 0 or less receives 2 points.

No penalty is given for deviations below 0.1%, which can result from the rounding of the data, or to certificates already flagged by `W7_S2`, where the fact is the same; no signal is computed with simulated systems, with other carriers (coal, gaseous biomass, district cooling, district heating combined with fuels) or with missing or zero floor area or index. The check applies to the certificates submitted from 17 October 2016 (CENED+2 version 1.1.6). Before that version, the index and the consumption are inconsistent in 4.5–8.0% of the certificates submitted each month, from November 2015 to September 2016, against about 0.1% from November 2016; these earlier cases are recorded by `W24_S2` (Section 4). The check flags 872 certificates (0.08%).

### Seasonal average system efficiency (`W5_S1`)

All efficiency variables (those with the `eff_` prefix) are tested for negative values (penalty 2) and outliers on $`\log_{10}(x)`$ within each of the nine system groups, which are penalized by 1 or 2 according to their severity. Zero values are considered valid and excluded from the transformation. Aggregating per-variable penalties yields `W5_S1`, where higher scores indicate the presence of implausible or extreme efficiency values. The value 999.99 is not treated as a measurement when the non-renewable primary energy of the same service is 0 and the certificate was submitted on or after 15 October 2019 (CENED+2 version 1.1.11): it is excluded from the computation of the fences and receives no penalty, and the certificate is recorded by the check `W21_S2` (Section 4). In the data, the efficiency corresponds to the ratio between the useful energy demand and the non-renewable primary energy of the service (for heating, the two coincide within 5% in 99.9% of the certificates). When the non-renewable energy is 0, the file reports 999.99 from version 1.1.11 onwards (30,875 values for cooling, 1,297 for domestic hot water and 476 for heating), whereas before that version the same case almost always had an efficiency of 0. The 15 values above one million also correspond to a non-renewable energy of 0, but they are not a fixed value and are treated as ordinary values.

`W5_S1` is divided into three checks, one for each service: `W5a_S1` heating, `W5b_S1` domestic hot water and `W5c_S1` cooling. The other seven efficiency variables are not checked, because they are always empty or almost always zero. The fences are computed within the nine system groups; the value 999.99 (`W21_S2`), the efficiencies of simulated services and, for domestic hot water, the code 0.51 are excluded from the fences and receive no penalty. The code 0.51 is written by the software, from version 1.1.3 (5 April 2016), for electric domestic hot water without losses when the field of the generator is empty: the efficiency is 1 / 1.95 and the renewable share of the index is 0.47 / 2.42, the values that follow from the primary energy factors of grid electricity. The following rules depend on the generator:

- heating with a combustion generator as first generator and no district heating: on the low side, 1 point below 0.36 instead of the fence. The value 0.83 × 0.80 × 0.866 × 0.65 / 1.05 = 0.36 is obtained from the efficiencies of the subsystems in DDUO 2456/2017, Annex H (Tables 8.II, 8.VIII and 11.VI; 0.80 for control is an estimate from Table 8.IV), and from the primary energy factor of natural gas;

- domestic hot water with a combustion generator: on the low side, 1 point below 0.07 instead of the fence, a limit agreed with the energy assessor;

- heating and domestic hot water, high side: combustion generators receive 1 point above 1 only when the renewable index of the service is below 5% of the non-renewable one, since the highest precalculated efficiency of gas generators is 104% (DDUO 2456/2017, Annex H, Table 11.IX), about 0.99 with the factor of natural gas; district heating has no high-side signal, because its factors are certified by the operator (DDUO 2456/2017, points 6.3–6.6); the other systems have the fence, but no high-side signal where the renewable index is at least equal to the non-renewable one;

- cooling: fences on both sides.

The three checks flag 36,656 certificates together.

### Installation year vs. construction year (`W6_S1`)

This diagnostic checks the temporal consistency between each system’s installation year (heating, cooling, domestic hot water, etc.) and the building’s construction year. For each system, a lower admissible bound is derived from the construction-year class, and installations preceding it are flagged (penalty 1). Missing values are not penalized. The check assigns one point per certificate, because installation years compared with the same construction year are a single fact. A signal does not necessarily indicate an error: the construction year can be that of a renovation carried out after the installation of the generator, since the regional guide to the EPC self-check tool asks for the construction period that best characterizes the building from a technical point of view (Aria S.p.A., 2023, §2.1), and the CENED+2 user manual allows a period instead of the precise year when the latter is not known (Module C, p. 21). The check flags 6,297 certificates.

### Construction year (`W7_S1`)

The plausibility of the raw construction-year variable (`anno_costruzione`) is verified independently of its cleaned categorical counterpart (`AnnoCostruzione`). Values earlier than 1400 or later than 2025 are considered implausible and receive a penalty of 1, while all other numeric entries are left unpenalized. The resulting indicator, `W7_S1`, captures unrealistic or temporally inconsistent construction years within the dataset.

### Nominal power of the generators (`W8a_S1–W8g_S1`)

These checks compare the nominal power of the generators with the floor area that they serve (the cooled floor area for cooling, the heated floor area otherwise), in kW/m², with one check for each service: `W8a_S1` heating, `W8b_S1` domestic hot water, `W8c_S1` cooling, `W8d_S1` mechanical ventilation and `W8g_S1` renewable production. The generators are taken from the seven system fields of the certificate. Simulated generators are excluded, while the real generator of an undersized heating system is kept; the same generator declared twice in the same service is summed, and the same generator (type and power) declared in two services is counted once, in the first service. Outliers are identified with Tukey’s fences on log10 of kW/m² within strata defined by system group and generator type; when a stratum has fewer than 1,000 values, the groups are pooled for that type.

In whole buildings and groups of units, all generators are compared. In single units, the comparison includes the generators up to 35 kW, electric water heaters and Joule-effect generators also above 35 kW (where the power is often written in watts instead of kW), and photovoltaic systems: 35 kW is usually the largest power installed in a flat, according to the energy assessor. Photovoltaic systems are compared like the other generators because, when a system also serves units not included in the calculation, its peak power is entered pro rata to the gross heated volume of the unit (CENED+2 user manual, Module E, §E\|11.1); in units with a central thermal generator, they form strata of their own. Electric water heaters up to 35 kW have fixed limits: 1 point below 0.80 kW, a value to be flagged according to the energy assessor, or above 3.3 kW, the power of a domestic electricity meter (ARERA). A missing or zero power receives 1 point for each generator, and a declared mechanical ventilation with missing or zero power receives 1 point (Module E, §E\|8.1). For the boilers of autonomous systems, the code also offers the thresholds of the Lombardy Region, 1 point below 0.05 or above 1 kW/m² (DDUO 3254/2019, risk factor C), instead of the fences.

For photovoltaic systems, the peak power is not mandatory for energy certification (Module E, pp. E\|89–E\|90), but the field behaves as the peak power: where it is positive, the production (self-consumption plus exported energy) has a median of 1,016 kWh per kW per year, and lies between 906 and 1,099 in 80% of the certificates. The power is zero or missing in only 124 of the 85,135 certificates with a photovoltaic system, 104 of which were submitted before 15 January 2016 (version 1.1.0), when no photovoltaic system has a power; these values are treated as anomalies. The consistency between the number of units declared by a single unit and a heating or domestic hot water generator above 35 kW (113,906 certificates) receives no penalty here and is part of the recurrence `W30_S2` (Section 4). The five checks flag 11,973, 26,330, 8,165, 6,086 and 3,199 certificates, respectively.

### CO2 emissions (`W9_S1`)

This check examines the CO<sub>2</sub> emissions per square meter with Tukey’s fences on log10 within the nine system groups. Each fact gives a single signal: there is no penalty when the emissions are the same number as a consumption already flagged by `W2_S1` in the same direction (natural gas consumption per square meter × 1.986; grid electricity consumption per square meter × 0.4332), or as an index already counted in the `W4` family. There is no signal on the low side when biomass is present, because the emission factor of biomass is zero. The factors are those of DDUO 18546/2019, Annex H, Annex 2, Table III: 0 for biomass, 0.4332 for electricity and 0.1998 kg CO<sub>2</sub>eq/kWh for natural gas; 1.986 is 0.1998 multiplied by the energy of one cubic meter of natural gas used by the software, 9.94 kWh. Emissions are a global value and are checked also when a service is simulated. The check flags 5,140 certificates (0.46%).

### Periodic thermal transmittance equal to zero (`W10_S1`)

In this check, a periodic thermal transmittance Y<sub>IE</sub> equal to zero is an omitted value and receives 1 point in the certificates submitted from 15 January 2016, the date of CENED+2 version 1.1.0, which made final the section on nearly zero-energy buildings where Y<sub>IE</sub> is entered; a beta version of the section had been released with version 1.0.10, on 23 December 2015 (release notes of the two versions). In the certificates submitted in 2015, before version 1.1.0, Y<sub>IE</sub> is zero in 51.9% of the cases; these zeros are recorded by the check `W23_S2` among the values written by the software (Section 4). A zero value is different from a low value, which is checked by `W10_S2`: the energy assessor considers it a serious error. The check flags 70,026 certificates (6.28%).

**Figure 1.** Distribution of the total number of univariate inconsistencies (`Wtot_S1`) obtained by summing the seven diagnostic indicators (`W1_S1–W7_S1`). Bars represent the percentage of Energy Performance Certificates exhibiting zero, one, or multiple anomalies across the univariate checks.

<img src="figures/figure-1.png" width="680" alt="Figure 1">

## 4. Bivariate diagnostics

### Destination: residential vs non-residential (`W1_S2`)

A logical consistency check was applied to verify the mutual exclusivity of the two destination variables `residenziale` (residential use) and `non_residenziale` (non-residential use). According to the study design, exactly one of the two variables must be marked as “Yes”, while the other must be “No”. This rule is equivalent to an exclusive OR (XOR) condition between the two variables.

A control variable (`W1_S2`) was then defined as follows: *`W1_S2=0`* if exactly one of the two indicators was equal to 1 (valid condition), and *`W1_S2=1`* if both were equal to 0 or both were equal to 1 (inconsistent condition).

### Certificate scope: whole building vs single unit vs group of units (`W2_S2`)

A logical consistency check was applied to verify the mutual exclusivity among the three certificate scope variables `gruppo_unita_immobiliari` (group of units), `intero_edificio` (whole building), and `unita_immobiliare` (single unit). According to the study design, exactly one of these variables must be marked as “Yes”.

A control variable (`W2_S2`) was defined as follows: `W2_S2=0` if exactly one of the three indicators was equal to 1 (valid condition), and `W2_S2=1` if none or more than one indicator was equal to 1 (inconsistent condition). This rule is equivalent to a three-variable XOR (exclusive OR) condition.

### Number of units vs whole building (`W3_S2`)

The check applies the rule that an EPC refers to a single building unit, regardless of whether the unit shares its use, its air-conditioning systems and its characteristics with other units of the same building (DDUO 2456/2017, Annex, point 12.2). The exceptions are the buildings of point 11.2, letters b) and c): buildings with a Servizio Energia or Servizio Energia Plus contract, and public buildings with a contract for the management of the heating or air-conditioning systems. The check assigns 2 points to a whole building with more than 10 units, or to a group of units, without an admitted reason, which is read in the text of the reason “other”; a group of units is flagged also when the number of units is missing. It assigns 1 point, as a formal error, to a whole building with 2 to 10 units, and no point to a whole building with more than 10 units and an admitted reason. Garages, cellars and storage rooms are not counted among the units (collection of FAQ of the CENED website, ARIA S.p.A., update of 16 March 2023, FAQ 9.5 d). The check flags 10,104 certificates.

### Reason for certificate (`W4_S2`)

A logical consistency check was applied to the six variables describing the reason for certificate: `nuova_costruzione` (new construction), `passaggio_proprieta` (change of ownership), `locazione` (rental), `ristrutturazione_importante` (major renovation), `oggetto_altro` (other), and `riqualificazione_energetica` (energy improvement).  
The five reasons other than `oggetto_altro` are the standard reasons. According to the CENED+2 user manual (version of 15 October 2019, Module C, section “Motivazione APE”), more than one reason can be selected, provided that the reasons are compatible, and when “other” is selected the reason must be written in the text box (`oggetto_altro_txt`); the release notes of version 1.1.0 add the possibility of selecting a single reason different from the five on the first page of the certificate. “Other” can therefore be ticked together with a standard reason, and it counts as a reason only when its description is filled in, that is, not empty and different from “false”. A control variable (`W4_S2`) was defined as follows: `W4_S2=1` if no valid reason is given or if two or more standard reasons are ticked, and `W4_S2=0` otherwise. The warning for two or more standard reasons concerns 4 certificates. The text “false” appears in the description from 12 May 2021 onwards (CENED+2 version 1.1.12), always with “other” ticked. When “other” is the only reason ticked and its description is “false”, the certificate receives no penalty here and is recorded by the check `W22_S2`.

### Global energy class vs envelope and performance indicators (`W5_S2`)

A logical consistency check was applied to verify the coherence between the global energy class (`classe_energetica`) and the envelope (`pe`) and performance (`pi`) indicators. High energy classes (A4 or A3) are expected to correspond to good envelope and performance indicators, while low energy classes (F or G) should not be associated with high performance levels. A control variable (`W5_S2`) was defined to flag violations of the following logical conditions:

• `classe_energetica` ∈ `{A4, A3} AND pi = “Red”;`

• `classe_energetica` ∈ `{F, G} AND pi = “Green”;`

• `classe_energetica` ∈ `{A4, A3} AND pe = “Red”.`

Each violation increased `W5_S2` by 1.

Classes A4 and A3 with a red winter or summer indicator are not flagged when district heating, a heat pump or biomass appears among the systems of the certificate (type or carrier of heating, domestic hot water or renewable production): according to the energy assessor, a high class driven by the energy source is an explanation, not an anomaly. The rule on classes F and G with a green winter indicator is unchanged. The check flags 176 certificates.

### Energy class vs new construction (`W6_S2`)

A logical consistency check was applied to verify the coherence between the global energy class (`classe_energetica`) and the `nuova_costruzione` (new construction) indicator reported in the EPC. Newly constructed buildings are expected to achieve high energy efficiency ratings and should not fall into low energy classes (E, F, or G).

A control variable (`W6_S2`) was defined based on the following logical condition:

`nuova_costruzione = “Yes” AND classe_energetica` ∈ `{E, F, G}.` 

Records satisfying this condition were flagged (`W6_S2=1`), whereas all others were considered consistent.

### Energy carrier versus consumption consistency (`W7_S2`)

This diagnostic verifies the internal consistency between the declared energy carriers and the corresponding energy consumption values reported in the certificate.

Each energy system (space heating, cooling, domestic hot water, etc.) is associated with one or more energy carrier variables, for example, natural gas, fuel oil, electricity, biomass, or district heating. The variables considered include all those describing the carrier used by each subsystem (such as `ci_vettore_energetico_1`, `ce_vettore_energetico_2`, `pa_vettore_energetico`, and others).

To ensure comparability across systems, carrier labels were first harmonized (e.g., *gasolio e olio combustibile* → *gasolio*). Each declared carrier was then matched to its corresponding consumption variable (e.g., *gas_naturale* → *consumi_gas_naturale*, *energia_elettrica* → *consumi_energia_elettrica*).

For each record, the algorithm checks whether the consumption values associated with the declared carriers are logically consistent, that is, strictly positive and non-missing. Whenever one or more of the matched consumption variables are zero, negative, or missing, a warning is raised (`warn_ve_cons`), proportional to the number of inconsistencies detected.

Three rules complete the matching. In the fields of renewable production, a photovoltaic system is compared with the photovoltaic item and a solar thermal system with the solar thermal item, whatever the declared carrier: the two systems are identified from the system type (`pfr_tipo_impianto_1`, `pfr_tipo_impianto_2`), because the carrier of a photovoltaic system is electricity. For the carrier *biomasse liquide e gassose* (liquid and gaseous biomass), it is sufficient that one of the two corresponding items, liquid biomass or gaseous biomass, is positive. For electricity, it is sufficient that either the electricity item or the photovoltaic item is positive, because electricity can come from the grid or from photovoltaic production. The rules on solar energy and electricity follow the definition of on-site renewable sources of DDUO 18546/2019 (Annex H, §2.1.1), which include the solar energy captured within the system boundary by solar collectors and photovoltaic panels. The rule on biomass reflects DM 26/06/2015, where *biomasse liquide e gassose* is a single carrier in the table of conversion factors, whereas liquid and gaseous biomass are separate rows in the table of energy sources of the certificate (Guidelines for the EPC, Appendix B).

The check follows the chain of the systems, from the declaration to the data, with four rules: (1) a real generator of heating, cooling or domestic hot water whose service has a zero energy performance index (the value 999.99 of `W21_S2` excluded) receives 1 point for each system field; (2) a declared carrier or renewable system whose consumption item is missing or not positive receives, with the matching rules above, 1 point for each missing item rather than for each declaration, so that a carrier declared for several services counts once; (3) a heat pump in the list of renewable systems with a zero or missing energy taken from the environment (item “other”) receives 1 point from CENED+2 version 1.1.9 (9 January 2018), when the heat pump is the only real heating generator and no system is undersized; (4) summer air conditioning declared without a cooling generator, and mechanical ventilation declared with a zero ventilation index, receive 1 point each.

In rule 2, biomass is checked only when it is the only real heating generator and the system is not undersized: in bivalent systems, the contribution of biomass is set to zero when certain devices are not present (DDUO 2456/2017, Annex H, §11.8.4.1, on the share of useful energy attributed to biomass generators in bivalent systems), so that a zero biomass consumption next to another generator can be correct. A photovoltaic system without self-consumption is not flagged when energy is exported and grid electricity is zero, because the surplus produced on site and exported does not contribute to the energy performance of the building (DM 26/06/2015, minimum requirements, Annex 1, §1.1, paragraph 1, letter d, point ii). Rule 3 starts from version 1.1.9, which introduced further checks of reasonableness and admissibility on the data of the systems (release notes); rules 1 and 4 follow from the chain of the systems: a real generator produces an energy performance index of its service, and a declared service has a system. The check flags 41,621 certificates.

This procedure allows the identification of incoherent cases, such as systems declaring the use of a given energy source but reporting no corresponding consumption, or implausible negative readings, thus ensuring the internal validity of the energy-balance information provided in the dataset.

### Consumption versus energy carrier consistency (`W8_S2`)

This diagnostic mirrors the previous check (`W7_S2`) but applies the verification in the opposite direction. Instead of starting from the declared energy carriers, the algorithm begins with the reported energy consumption values and checks whether the corresponding carriers are consistent with them.

For each record, all consumption variables with strictly positive values are identified and mapped to their expected carrier labels (e.g., *consumi_gas_naturale* → *gas_naturale*, *consumi_gpl* → *gpl*). The set of declared carriers is then retrieved from the fields describing each subsystem (such as `ci_vettore_energetico_1`, `ce_vettore_energetico_2`, `pa_vettore_energetico`, etc.), after harmonizing the carrier nomenclature (e.g., *gasolio e olio combustibile* → *gasolio*, *biomasse_liquide_e_gassose* → *biomasse_liquide* + *biomasse_gassose*).

The diagnostic then compares the two sets. Whenever a positive consumption is reported for an energy source that does not appear among the declared carriers or, for the items listed below, among the declared system types for that building, a warning is issued. The indicator counts the number of such mismatches per record, and its aggregated version (`W8_S2`) provides a measure of the overall inconsistency between the reported consumptions and the declared energy vectors.

The comparison follows four rules. First, for fuels (natural gas, LPG, diesel and fuel oil, coal), district heating and solid biomass, the carrier with the same name must be declared; for liquid and gaseous biomass, the carrier *biomasse liquide e gassose*. Second, for photovoltaic, solar thermal, wind, district cooling and the item “other” (`cons_Altro`), the corresponding system type must be declared in at least one service: a photovoltaic system, a solar thermal system (the solar thermal carrier is also accepted), a wind system, district cooling and, for “other”, a heat pump. Third, electricity is flagged only when neither a system nor the electric carrier is declared in any service. Fourth, when heating or domestic hot water is simulated, natural gas is not checked, because the calculation simulates a natural-gas generator (Section 3); an empty field that is not simulated is a missing value, and natural gas is checked.

These rules have the following basis. The solar energy captured by collectors and photovoltaic panels and the thermal energy taken from air, ground and water are on-site renewable sources (DDUO 18546/2019, Annex H, §2.1.1): they correspond to a system, not to a carrier with the same name. The item “other” appears for the first time on 24 February 2016, the date of CENED+2 version 1.1.2, whose release notes mention the calculation of the energy extracted from the environment in the presence of heat pumps; before that date no certificate with a heat pump has a positive value of this item, and overall 99.91% of the certificates with a positive value have a heat pump. We therefore read this item as the energy taken from the environment by heat pumps; the 90 certificates with a positive value and no heat pump remain flagged. Electricity is also consumed by the auxiliaries of the systems of each service (DDUO 18546/2019, Annex H, §2.5), so that a positive electricity consumption is consistent with any declared system. The simulated system has no electricity consumption of its own, because the efficiencies of the standard system already include the auxiliaries (DDUO 18546/2019, Annex B, §1.2.1, point 6); the 49 certificates with a positive electricity consumption and no declared system all have simulated heating.

The check also follows the chain of the systems, from the data to the declaration. In addition to the rules above, applied item by item, it assigns 1 point for: an energy performance index of heating or domestic hot water above zero without a system (neither real nor simulated; the code 0.51 of domestic hot water excluded); a cooling index above zero without a cooling generator; a real cooling generator with summer air conditioning declared as “No”; and a ventilation index above zero without a declared mechanical ventilation. A consumption of solar thermal, photovoltaic or wind energy without the corresponding system is not flagged when both fields of the renewable systems are filled, because a third system does not appear in the file while its consumption does. The check flags 2,286 certificates.

This control complements `W7_S2` by ensuring bidirectional coherence between the declared energy systems and their corresponding consumption data, thereby strengthening the internal reliability of the energy certificate database.

### Consistency between Energy Class and EPgl,nren (`W9_S2`)

Verifying the consistency between the energy class and the non-renewable global energy performance index (EPgl,nren) is crucial for EPCs. The energy class represents the final and most visible outcome of the certification process. It is the element used by citizens, technicians, and the real estate market to evaluate a building’s energy performance.

The energy class is directly derived from the EPgl,nren value through predefined regulatory thresholds. Therefore, any inconsistency between the two compromises the reliability of the entire energy certification system. Such discrepancies may result from data-entry errors, computational mistakes, or intentional data manipulation.

In Lombardy, these aspects are governed by the Regional Decree DDUO 6480/2015, which regulates building energy efficiency and the EPCs. According to this decree, the energy class must be determined based on the ratio:

```math
r_{EP}\  = \frac{EPgl,nren}{EPgl,nren,rif}
```

where EPgl,nren,rif is the non-renewable global energy performance index of a reference building. This reference building is a “virtual” construction with the same geometry, orientation, and location as the actual building, but with standardized technical characteristics defined by regulation (e.g., thermal transmittance, system efficiency, etc.).

For each energy class, the threshold values of EPgl,nren (defined as the product of a class-specific constant and EPgl,nren,rif) are reported in Table 5 of the DDUO 6480/2015 decree. These class-specific constants therefore represent the threshold values for the $`r_{EP}`$ ratio.

**Table 1.** Classification scale of buildings based on the non-renewable global energy performance index, reproduced from Table 5 (p. 24) of Decree DDUO 6480/2015.

<img src="figures/table-1.png" width="680" alt="Table 1">

The check verifies that the classes reported in the certificate are consistent with each other. The scale of the classes is defined from the non-renewable global index of the reference building, EP<sub>gl,nren,rif,standard</sub>, which separates classes A1 and B (DDUO 2456/2017, Annex, point 16.2, and Table 4 of point 16.3): each class corresponds to an interval of the ratio between EP<sub>gl,nren</sub> and this reference value (Table 1). The certificate reports several pairs of index and class computed on the same scale: the building, the comparable new building, the recommended interventions 1–7 and the set of interventions. Each pair bounds the reference value S: if the class extends from lo to hi times S, then EP / hi ≤ S \< EP / lo, with a tolerance of 0.5%. The check assigns 1 point when no value of S is consistent with all the pairs.

Intervention 4 (summer air conditioning), when the building has no cooling, and intervention 5 are excluded, because they add a service and change the reference: only the services actually present in the building are considered, except heating and, in the residential sector, domestic hot water, which are always considered present (point 16.4). For the same reason, intervention 7 and the set of interventions are excluded when intervention 4 or 5 is among the single interventions. The check flags 34,857 certificates.

### Consistency between periodic thermal transmittance and year of construction (`W10_S2`)

The periodic thermal transmittance (Y<sub>IE</sub>) quantifies the ability of a building envelope to attenuate and delay heat transfer under periodic thermal loads, such as daily temperature fluctuations. It is a key parameter for assessing the dynamic thermal behavior of opaque components and their contribution to summer comfort and overall energy performance. Within EPCs, an accurate estimation of this index is essential, as unrealistic or inconsistent values can lead to significant errors in the evaluation of cooling demand and in the assignment of the energy class. For this reason, a systematic quality control of the periodic thermal transmittance data is necessary to ensure the physical consistency and reliability of EPC records.

The check assigns 1 point when at least one of the following conditions holds:

- Y<sub>IE</sub> above 1, a plausible limit;

- Y<sub>IE</sub> above 0.18 for buildings constructed from 2016, above 0.20 for new constructions and above 0.20 for buildings constructed from 2009 to 2015 (the limit for horizontal and inclined opaque walls of DGR VIII/8745/2008 and DPR 59/2009), only where the national summer requirement applies: outside climatic zone F, where the monthly mean irradiance on the horizontal plane in the month of maximum summer insolation, I<sub>m,s</sub>, is at least 290 W/m² (DM 26/06/2015, minimum requirements, Annex 1, §3.3, point 4, letter b). In Lombardy the condition is never met, since I<sub>m,s</sub> ranges between 242 and 285 W/m² in the twelve provinces (DDUO 6480/2015, Annex H, Annex 1, Table III, with the method of UNI 10349-1), so that these rules do not flag any certificate; in a region where the condition is met, they apply province by province;

- classes A2–A4 with Y<sub>IE</sub> above 0.20, only when no energy source explains the class (district heating, heat pump or biomass, as in `W5_S2`);

- Y<sub>IE</sub> missing;

- Y<sub>IE</sub> above 0 and below 0.008 in classes B–G, a lower limit indicated on a physical basis by the energy assessor.

For buildings constructed after 2006, the code also offers a limit of 0.30 as an option. Y<sub>IE</sub> equal to zero is checked by `W10_S1` and `W23_S2`, and A<sub>sol</sub> equal to zero by `W3_S1`. The check flags 48,846 certificates.

### Consistency of EPgl,nren values for new constructions (`W11_S2`)

The check applies to new constructions with a construction year from 2016 and assigns 1 point for each of two rules: (1) a renewable share below 50%, computed on heating, domestic hot water and cooling together or on domestic hot water alone; buildings whose heating and domestic hot water are entirely supplied by district heating, and single units with a generator above 35 kW (central system), are excluded; (2) no electric system from renewable sources, that is, no photovoltaic or wind system in the list of renewable systems and no photovoltaic or wind production; certificates with both fields of the list filled are excluded.

The rules follow the obligations to integrate renewable sources that apply from 1 January 2016 to new buildings and to major renovations of first level: coverage by renewable sources of 50% of the primary energy demand for domestic hot water and of 50% of the sum of the demands for domestic hot water, heating and cooling, and the installation of electric systems powered by renewable sources (DDUO 2456/2017, Annex, point 6.14, letter c). The first two obligations do not apply to buildings connected to a district heating network that covers their whole heat demand for heating and domestic hot water (point 6.16, iii). The check flags 5,820 certificates.

### Recommended interventions (`W12_S2`)

The recommended interventions are a mandatory element of the EPC: their absence is a failure of the certifier and is verified in the conformity checks. The indication can be omitted only for buildings in classes A3 and A4, when the certifier declares that further interventions are not cost-effective, and, from 4 January 2020, also for EPCs issued for new construction or major renovation. A recommended intervention must improve the energy performance of the building in terms of both EP<sub>gl,nren</sub> and achievable class, or improve EP<sub>gl,nren</sub> for the same class (DDUO 2456/2017, Annex, point 12.14; DDUO 18546/2019, Annex, point 12.14, published on 4 January 2020). This check assigns 1 point for each element of the section of recommended interventions that does not conform to these rules:

- a section without interventions, with the exemptions above;

- a building without heating system (simulated because absent) with no single intervention on the opaque or transparent envelope, from 21 October 2015 (MISE FAQ 14), with the same exemptions;

- each intervention with an achievable index equal to zero, a payback time equal to zero, or an achievable index not better than the current one;

- the set of interventions, when the cumulative intervention is reported without single interventions; when, with a single intervention, the cumulative and the single intervention differ by more than 0.05 kWh/m² and both are different from zero; when the cumulative is missing with two or more single interventions; or when, with two or more single interventions that all improve the index, the cumulative is worse than the best single intervention by more than 0.05 kWh/m².

The cumulative intervention is the result of all the interventions together (DM 26/06/2015, Guidelines for the EPC, Appendix B; CENED+2 user manual, Module F, F\|8); the tolerance of 0.05 kWh/m² ignores small differences in the decimals. A payback time equal to zero is flagged because, according to the energy assessor, it is almost always different from zero. Until CENED+2 version 1.1.10 (15 October 2018), EPCs with an empty section could be registered; according to the release notes, this version added a check in the regional register that prevents their registration. The check flags 209,835 certificates (18.8%).

### Software-generated values (`W20_S2–W24_S2`)

Five checks record values written by the CENED+2 software that are not measurements. A value is recorded by these checks when three conditions hold: it appears or disappears from a given version of the software; the reason for it is not clearly documented in the release notes or in the regulations; and it would change the result of one of the other checks. For example, the missing label of the simulated systems is not recorded here, because the calculation of the simulated efficiency could be reconstructed from the regulations (Section 3).

- `W20_S2`: at least one consumption item is empty, heating or domestic hot water is simulated, and the certificate was submitted on or after 12 May 2021 (version 1.1.12). These items receive no penalty in `W2_S1`.

- `W21_S2`: at least one efficiency equals 999.99 while the non-renewable primary energy of the same service is 0, and the certificate was submitted on or after 15 October 2019 (version 1.1.11). These values receive no penalty in `W5_S1`.

- `W22_S2`: “other” is the only reason ticked and its description is “false”, and the certificate was submitted on or after 12 May 2021 (version 1.1.12). These certificates receive no penalty in `W4_S2`. When a standard reason is also ticked, the result of `W4_S2` does not depend on the text “false”, and the case is not recorded.

- `W23_S2`: Y<sub>IE</sub> equals zero and the certificate was submitted before 15 January 2016 (version 1.1.0, which made final the section on nearly zero-energy buildings). These certificates receive no penalty in `W10_S1`.

- `W24_S2`: the non-renewable global index and the consumption, both calculated by the software, are inconsistent with each other (the condition of `W4l_S1`), and the certificate was submitted before 17 October 2016 (version 1.1.6). These certificates receive no penalty in `W4l_S1`.

Each check assigns one point per certificate. Each check uses the same function of the code with which the corresponding check (`W2_S1`, `W5_S1`, `W4_S2`, `W10_S1` and `W4l_S1`) identifies the cases that are not penalized, so that the cases without penalty in that check are exactly those recorded by the new one, and each case is counted only once. `W20_S2`, `W21_S2`, `W22_S2`, `W23_S2` and `W24_S2` flag 19,133 (1.72%), 31,926 (2.87%), 20,936 (1.88%), 9,474 (0.85%) and 5,596 (0.50%) certificates, respectively, and 84,462 certificates (7.6%) are flagged by at least one of them.

The reason why the software writes these values is not clearly documented (for `W20_S2`, the release notes of version 1.1.12 document only the automatic simulation of the missing services; for `W24_S2`, the release notes of version 1.1.6 do not mention it). We associate the values with the software releases because they appear or disappear at the release dates: before those dates the values are absent from the archive or the same cases are recorded differently (`W20_S2`, `W21_S2`, `W22_S2`), or they are frequent until the release and rare afterwards (`W23_S2`, `W24_S2`). We believe that they are encoding issues but, in the absence of clear evidence, we record them separately. Being defined as separate checks, they can be included in or excluded from the overall score, depending on the purpose of the analysis (Section 6.3).

In the multivariate models of Sections 5 and 6 (XGBoost, Extended Isolation Forest and autoencoder), the value 999.99 recorded by `W21_S2` enters as 0, the value that the same case almost always had before version 1.1.11; in the dataset the value is left unchanged. If it were treated as a missing value, the Extended Isolation Forest and the autoencoder would not score these certificates. In a test of the three possible treatments (as a number, as a missing value, as 0), the share of certificates with `Wtot` = 0 changed by less than 0.2 percentage points.

### Recurrences outside the overall score (`W30_S2, W31_S2`)

Two further checks record recurrent errors without entering the overall score; each assigns 1 point per certificate. `W30_S2` flags a single unit (neither a whole building nor a group of units) that declares one unit in the building, a frequent error documented by the Friuli Venezia Giulia Region (*Errore frequente negli APE: oggetto dell’attestato/numero unità immobiliari*, 29 May 2025); the consistency at 35 kW of `W8a_S1`–`W8g_S1` is a subset of these cases. `W31_S2` flags grid electricity equal to zero or missing, without photovoltaic systems or production, without services with an electric carrier and a missing item (those cases are flagged by `W7_S2`), and with at least one real system; with simulated systems only, a zero value is correct. The energy assessor flagged the second case in the blind assessment, and indicated that the electricity of the auxiliaries is optional data. The two checks flag 432,162 (38.8%) and 343,009 (30.8%) certificates. They show recurrent practices in filling in the certificate that a controller could examine; recording them outside the overall score is a choice of the authors.

**Figure 2.** Distribution of the total number of cross-variable inconsistencies (`Wtot_S2`) in the dataset. Bars represent the percentage of Energy Performance Certificates showing zero, one, or multiple inconsistencies across the twelve logical checks and the five checks on software-generated values (`W20_S2`–`W24_S2`); without the latter, the share of certificates with `Wtot_S2` = 0 is 71.5% instead of 66.2%.

<img src="figures/figure-2.png" width="680" alt="Figure 2">

## 5. Regression-based diagnostic

The third stage of the quality assessment focuses on regression-based diagnostics aimed at identifying records that substantially deviate from expected physical or statistical relationships. In this framework, multivariate regression models are estimated on large, homogeneous subsets of EPCs sharing the same configuration of energy vectors. These subsets ensure that model coefficients represent comparable technological and system contexts. The third stage also includes two XGBoost models, estimated on the whole dataset (`W6_S3` and `W7_S3`; Sections 5.1 and 5.2). The description that follows refers to the linear regression models (`W1_S3–W5_S3`).

For each record, residuals and model-derived metrics are used to detect anomalous or implausible patterns. Observations showing significant deviations from the regression-predicted behaviour are classified as outliers and penalized in the overall EPC quality score.

In the regression-based diagnostics stage, the chosen models act as implicit representations of the “normal” multivariate relationships among key EPC variables. In a sense, the regression serves to learn the typical conditional structure of the data: once a model is fit on a majority of certificates—within reasonably homogeneous subgroups delineated by energy-vector configuration—outlier detection is conducted by examining deviations (i.e. residuals or prediction errors) that diverge from the learned norm.

This approach is analogous to unsupervised methods such as isolation forests or autoencoders, which learn a model of the “normal” data manifold and flag observations that lie far from it. For instance, Isolation Forest isolates instances by repeated random partitioning: anomalies are those that require fewer splits to isolate, because they tend to differ more from the bulk of the data. Autoencoders, similarly, learn a compressed representation of typical data; points that reconstruct poorly (i.e. yield large reconstruction error) are considered anomalous.

Here, in our hybrid regression-based scheme, the model residuals play the role of a divergence score from the learned norm. Records whose residuals exceed empirical thresholds can therefore be classified as outliers and penalized in the EPC quality scoring. Because our models are estimated within energy-vector subgroups, this method respects heterogeneity in system configurations and avoids forcing one global relationship across incompatible types.

To ensure that regression models are estimated on homogeneous populations, records were partitioned into configurations defined by the combination of energy vectors reported in the EPC. Specifically, six categorical variables were used to characterize the vector mix across systems (*ci_vettore_energetico_1*, *ci_vettore_energetico_2*, *ce_vettore_energetico_1*, *pa_vettore_energetico*, *pfr_vettore_energetico_1*, *pfr_vettore_energetico_2*). For each record, these variables were concatenated into a composite label uniquely identifying the energy-vector configuration; records sharing the same configuration were assigned the same label (*group_label*).

Configuration sizes were then tabulated. Only configurations with more than 2,500 certificates were considered eligible, to guarantee stable parameter estimates and outlier detection thresholds. The models were estimated on the most homogeneous eligible configurations, each with more than 7,000 certificates and together covering 77% of the archive. Table 2 reports the configurations with more than 7,000 certificates and their energy-vector composition.

**Table 2.** Energy-vector configurations of Energy Performance Certificates defined by the combination of energy vectors used for space heating (*ci_vettore_energetico_1*, *ci_vettore_energetico_2*), cooling (*ce_vettore_energetico_1*), domestic hot water (*pa_vettore_energetico*), and renewable energy generation (*pfr_vettore_energetico_1*, *pfr_vettore_energetico_2*). The number N of certificates in each configuration is also reported. Only configurations with more than 7,000 certificates are shown.

| `Group label`             | `N`      | `ci_vettore_energetico_1` | `ci_vettore_energetico_2` | `ce_vettore_energetico_1` | `pa_vettore_energetico` | `pfr_vettore_energetico_1` | `pfr_vettore_energetico_2` |
|---------------------------|----------|---------------------------|---------------------------|---------------------------|-------------------------|----------------------------|----------------------------|
| `GAS_N_N_GAS_N_N`         | `521865` | `Natural gas`             |                           |                           | `Natural gas`           |                            |                            |
| `GAS_N_ELE_GAS_N_N`       | `203447` | `Natural gas`             |                           | `Electricity`             | `Natural gas`           |                            |                            |
| `GAS_N_N_ELE_N_N`         | `48908`  | `Natural gas`             |                           |                           | `Electricity`           |                            |                            |
| `GAS_N_N_N_N_N`           | `28623`  | `Natural gas`             |                           |                           |                         |                            |                            |
| `N_N_N_N_N_N`             | `18871`  |                           |                           |                           |                         |                            |                            |
| `ELE_N_ELE_ELE_ELE_ELE`   | `17839`  | `Electricity`             |                           | `Electricity`             | `Electricity`           | `Electricity`              | `Electricity`              |
| `GAS_N_ELE_GAS_ELE_N`     | `16028`  | `Natural gas`             |                           | `Electricity`             | `Natural gas`           | `Electricity`              |                            |
| `GAS_N_ELE_ELE_N_N`       | `15310`  | `Natural gas`             |                           | `Electricity`             | `Electricity`           |                            |                            |
| `GAS_ELE_ELE_GAS_ELE_ELE` | `13850`  | `Natural gas`             | `Electricity`             | `Electricity`             | `Natural gas`           | `Electricity`              | `Electricity`              |
| `GAS_ELE_N_GAS_ELE_ELE`   | `12358`  | `Natural gas`             | `Electricity`             |                           | `Natural gas`           | `Electricity`              | `Electricity`              |
| `GAS_GAS_N_GAS_N_N`       | `11924`  | `Natural gas`             | `Natural gas`             |                           | `Natural gas`           |                            |                            |
| `TEL_N_N_TEL_N_N`         | `11598`  | `District heating`        |                           |                           | `District heating`      |                            |                            |
| `TEL_N_N_GAS_N_N`         | `10292`  | `District heating`        |                           |                           | `Natural gas`           |                            |                            |
| `GAS_N_N_GAS_SOL_N`       | `9591`   | `Natural gas`             |                           |                           | `Natural gas`           | `Solar thermal`            |                            |
| `ELE_N_N_ELE_ELE_ELE`     | `8657`   | `Electricity`             |                           |                           | `Electricity`           | `Electricity`              | `Electricity`              |
| `TEL_N_N_ELE_N_N`         | `8408`   | `District heating`        |                           |                           | `Electricity`           |                            |                            |
| `TEL_N_ELE_TEL_N_N`       | `7780`   | `District heating`        |                           | `Electricity`             | `District heating`      |                            |                            |
| `ELE_N_ELE_ELE_ELE_N`     | `7223`   |  `Electricity`            |                           |  `Electricity`            |  `Electricity`          |  `Electricity`             |                            |

### `GAS_N_N_GAS_N_N + GAS_N_N_N_N_N + GAS_GAS_N_GAS_N_N` configurations (`W1_S3`)

A regression-based diagnostic was developed to identify records whose reported natural gas consumption deviates from the expected relationship with building characteristics and energy performance. The analysis focused on the union of three configurations representing buildings whose energy systems rely almost exclusively on natural gas: (1) buildings using gas for both space heating and domestic hot water, with no other energy vector; (2) buildings using gas solely for space heating; and (3) buildings with multiple gas-fueled systems, such as primary and secondary heating circuits and domestic hot water.

The following linear regression model was fitted:

```math
\log_{10}\left( \mathrm{cons\_GasNatur} \right) = \beta_{0} + \beta_{1} \cdot \log_{10}\left( 1 + \mathrm{SupUtileRisc} \right) + \beta_{2} \cdot \log_{10}\left( 1 + \mathrm{ep\_gl\_nren} \right)
```

where `cons_GasNatur` denotes the consumption of natural gas, `SupUtileRisc` the heated surface area, and `ep_gl_nren` as the non-renewable global performance index. Records with missing values in any of these variables or with zero natural gas consumption were excluded from model fitting.

For each record included in the regression, the residual was computed and expressed as a relative percentage error with respect to the log-transformed consumption. This error served as a measure of deviation from the model’s predicted “normal” behavior. The function `step4_warn_resid_errpct()` then discretized the residual percentage error into a three-level penalty according to two thresholds (2.5% and 5%), corresponding to increasing levels of inconsistency (0 = none; 1 = moderate; 2 = severe). The resulting penalties were merged into the main dataset to form the regression-based indicator `W1_S3`. Records not included in the modeled subgroups, or excluded due to missing or zero values, received a neutral score (`W1_S3=0`).

The fitted regression model yielded an R² of 0.996, indicating an excellent fit. Overall, 2,147 of 562,380 certificates (0.38%) were assigned a penalty of `W1_S3=1`, and 1,392 certificates (0.25%) a penalty of `W1_S3=2`.

### `ELE_N_ELE_ELE_ELE_ELE, ELE_N_ELE_ELE_ELE_N, ELE_N_N_ELE_ELE_ELE` configurations (`W2_S3`)

A regression-based diagnostic was developed to identify records whose reported electricity consumption deviates from the expected relationship with building characteristics and energy performance. The analysis focused on the union of three homogeneous configurations representing all-electric buildings, in which electricity is used as the sole energy vector for space heating, cooling, domestic hot water production, and renewable-based systems. A linear regression model was fitted on the logarithmic scale, with $`\log_{10}\left( \mathrm{cons\_EnergElettr} \right)`$ as the dependent variable and $`\log_{10}\left( 1 + \mathrm{SupUtileRisc} \right)`$ (heated surface area) and $`\log_{10}\left( 1 + \mathrm{ep\_gl\_nren} \right)`$ (non-renewable global performance index) as predictors. Records with zero electricity consumption or missing values were excluded from model fitting. Residuals were expressed as relative percentage errors with respect to the observed values, and penalties were assigned according to two predefined thresholds: a value of 1 for moderate deviations (2.5% \< ∣error∣ \< 5%) and 2 for large deviations (∣error∣ \> 5%).

The fitted regression model yielded an R² of 0.977, indicating an excellent fit. Overall, 240 of 33,621 certificates (0.71%) were assigned a penalty of `W2_S3=1`, and 531 certificates (1.58%) a penalty of `W2_S3=2`.

### `GAS_N_ELE_GAS_N_N` configuration (`W3_S3`)

A regression-based diagnostic was applied to the configuration characterized by natural gas used for space heating and domestic hot water production, and electricity as the energy vector for cooling. The model was fitted on the log-transformed scale, with natural gas consumption as the dependent variable and the following predictors: heated surface area (`SupUtileRisc`), non-renewable primary energy performance index for space heating (`ci_epnren`), and for domestic hot water production (`pa_epnren`).

```math
\log_{10}\left( \mathrm{cons\_GasNatur} \right) = \beta_{0} + \beta_{1} \cdot \log_{10}\left( 1 + \mathrm{SupUtileRisc} \right) + \beta_{2} \cdot \log_{10}\left( 1 + \mathrm{ci\_epnren} \right)\  + \ \beta_{3} \cdot \log_{10}\left( 1 + \mathrm{pa\_epnren} \right)
```

Records showing residual-based deviations exceeding predefined thresholds were penalized proportionally to the magnitude of the discrepancy.

The fitted regression model yielded an R² of 0.977, indicating an excellent fit. Overall, 2382 of 203,442 certificates (1.17%) were assigned a penalty of `W3_S3=1`, and 1805 certificates (0.89%) a penalty of `W3_S3=2`.

### `GAS_N_N_ELE_N_N` configuration (`W4_S3`)

A regression-based diagnostic was applied to the configuration characterized by natural gas as the energy vector for space heating and electricity for domestic hot water, with no other vectors present. The model was fitted on the logarithmic scale using a +1 offset to accommodate zeros, with natural gas consumption as the dependent variable and two predictors: heated surface area (`SupUtileRisc`) and the non-renewable primary energy performance index for space heating (`ci_epnren`). Records with zero natural gas consumption or missing values in the modeled variables were excluded prior to fitting.

```math
\log_{10}\left( \mathrm{cons\_GasNatur} \right) = \beta_{0} + \beta_{1} \cdot \log_{10}\left( 1 + \mathrm{SupUtileRisc} \right) + \beta_{2} \cdot \log_{10}\left( 1 + \mathrm{ci\_epnren} \right)
```

Residuals were converted into relative percentage errors with respect to the log-transformed outcome and mapped to a discrete warning score via two predefined thresholds: a penalty of 1 for moderate deviations (`2.5%<` ∣`error`∣ `≤5%`) and 2 for large deviations (∣`error`∣ `>5%`). The resulting penalties were merged back into the full dataset to form the indicator `W4_S3`; non-modeled records received `W4_S3=0`.

The fitted regression model yielded an R² of 0.99, indicating an excellent fit. Overall, 250 of 48,849 certificates (0.51%) were assigned a penalty of `W4_S3=1`, and 380 certificates (0.78%) a penalty of `W4_S3=2`.

### `GAS_N_N_GAS_SOL_N` configuration (`W5_S3`)

A regression-based diagnostic was applied to the configuration characterized by natural gas used as the energy vector for space heating and domestic hot water production, and solar energy as the vector associated with renewable production systems, with no other energy sources present.

The model was fitted on the logarithmic scale using a +1 offset to accommodate possible zero values. The dependent variable was the natural gas consumption (`cons_GasNatur`), while the predictors were the heated surface area (`SupUtileRisc`) and the non-renewable global performance index (`ep_gl_nren`).

```math
\log_{10}\left( \mathrm{cons\_GasNatur} \right) = \beta_{0} + \beta_{1} \cdot \log_{10}\left( 1 + \mathrm{SupUtileRisc} \right) + \beta_{2} \cdot \log_{10}\left( 1 + \mathrm{ep\_gl\_nren} \right)
```

Residuals were converted into relative percentage errors with respect to the log-transformed outcome and mapped to a discrete warning score via two predefined thresholds: a penalty of 1 for moderate deviations (`2.5%<` ∣`error`∣ `≤5%`) and 2 for large deviations (∣`error`∣ `>5%`). The resulting penalties were merged back into the full dataset to form the indicator `W5_S3`; non-modeled records received `W5_S3 =0`.

The fitted regression model yielded an R² of 0.982, indicating an excellent fit. Overall, 173 of 9,590 certificates (1.80%) were assigned a penalty of `W5_S3=1`, and 148 certificates (1.54%) a penalty of `W5_S3=2`.

Regression-based diagnostics were applied to the most homogeneous energy-vector configurations, covering 858,077 certificates (77% of the entire dataset). In total, five regression models were estimated on nine configurations defined by the combination of energy vectors used for space heating, cooling, domestic hot water production, and renewable systems. This represents a substantial portion of the dataset, ensuring broad applicability of the regression-based consistency checks.

Overall, 5,192 certificates (0.6%) were assigned a penalty of 1, indicating moderate deviations from model-predicted values, and 4,256 certificates (0.5%) received a penalty of 2, corresponding to large deviations.

The third stage also includes a complementary diagnostic approach based on machine learning. As in the regression-based controls described above, the objective is to learn/approximate the relationship between a dependent variable (in this case, the non-renewable global energy performance index, EPgl,nren) and a comprehensive set of building, system, and climatic variables. The two models are estimated on the whole dataset rather than within energy-vector subgroups. Their indicators, `W6_S3` and `W7_S3`, are counted in the third stage: `Wtot_S3 = W1_S3 + … + W7_S3`.

The learning algorithm adopted here is XGBoost, an ensemble method designed to capture complex, non-linear interactions among predictors (Chen and Guestrin, 2016). XGBoost is widely recognized as one of the most effective algorithms for structured datasets and frequently achieves state-of-the-art results in competitive machine-learning tasks (Shmuel, Glickman, and Lazebnik, 2025).

When the algorithm succeeds in identifying strong and consistent relationships, i.e., when the model accurately predicts EPgl,nren for a large portion of certificates, the resulting pattern can be interpreted as representing the “normal” behavior of the population. Certificates that substantially deviate from this well-defined normality are flagged as anomalies and assigned a penalty according to the magnitude of their deviation. More specifically, for each certificate, the absolute percentage deviation is computed between the declared value of log₁₀(EPgl,nren) and the corresponding value predicted by the XGBoost model. Records showing prediction errors above predefined thresholds receive progressively higher penalty levels within the warning system.

Two XGBoost predictive algorithms were trained:

- *XGBoost1*: the first using an extended set of predictors, and

- *XGBoost2*: the second using the same set excluding the two most influential variables identified in the first algorithm.

### 5.1 XGBoost1 (`W6_S3`)

The predictive algorithm XGBoost1 was trained using the following set of potentially predictive variables:

year of construction (`AnnoCostruzione`), heated floor area (`SupUtileRisc`), gross heated volume (`VolLordoRisc`), dispersing surface (`SupDisperd`), surface-to-volume ratio (`rapporto_sv`), heating energy performance index (`ep_h_nd`), climate zone (`zona_climatica`), certificate scope (`oggetto_attestato`), and CO₂ emissions (`emissioni_co2`), along with the characteristics of the main heating, auxiliary, and renewable systems (including system type, installation year, energy vector, and mean efficiency). This set of explanatory variables was partly defined following the criteria proposed by Buratti et al. (2014).

In the input of the two XGBoost models, the value 999.99 recorded by `W21_S2` in the efficiency variables enters as 0 (Section 4).

The predictive performance of the algorithm is summarized by the in-sample and out-of-sample coefficients of determination (R²), together with the error metrics reported in in Table 3.

**Table 3.** Error metrics (XGBoost1)

| **Metric** | **Train** | **Test** |
|------------|-----------|----------|
| RMSE       | 0.0121    | 0.0175   |
| MAE        | 0.0049    | 0.0057   |
| R²         | 0.998     | 0.996    |

These results indicate that the algorithm successfully captures the behavior of a large portion of EPCs, which can therefore be considered representative of the “normal” population. The absolute percentage error between observed and predicted values is then computed for each record. EPCs exhibiting prediction errors beyond predefined thresholds are classified as anomalous and assigned a penalty level within the warning system:

- errors between 2.5% and 5% receive penalty level 1,

- errors between 5% and 10% receive penalty level 2, and

- errors exceeding 10% receive penalty level 3.

This procedure enables the automatic attribution of a quality score to each certificate, highlighting cases that deviate substantially from the patterns learned from the broader, internally consistent dataset, and thereby improving the overall reliability assessment process.

Figure 3 presents the estimated variable importance for all explanatory variables used in XGBoost1. It is immediately evident that the variables most strongly associated with the response variable EPgl,nren are CO₂ emissions and the heating energy performance index. Consequently, a second algorithm, XGBoost2, was developed by retraining the model after removing these two predictors from the input set.

The distribution of the penalty levels assigned by the algorithm is shown below, providing an overview of how the certificates are classified according to their prediction errors. The penalties generated by XGBoost1 were stored in the variable `W6_S3` (Table 4).

**Table 4.** Count of penalties generated by XGBoost1

| **0**           | **1**       | **2**       | **3**      |
|-----------------|-------------|-------------|------------|
| 1103328 (99.0%) | 7676 (6.9‰) | 2647 (2.4‰) | 533 (0.5‰) |

### 5.2 XGBoost2 (`W7_S3`)

The XGBoost2 algorithm was trained using the same set of explanatory variables adopted for XGBoost1, except for CO₂ emissions (`emissioni_co2`) and heating energy performance index (`ep_h_nd`), which were excluded from the predictor set.

Its predictive performance is summarized in Table 5, and the importance of the remaining variables is shown in Figure 4.

**Table 5.** Error metrics (XGBoost2)

| **Metric** | **Train** | **Test** |
|------------|-----------|----------|
| RMSE       | 0.1291    | 0.1363   |
| MAE        | 0.0978    | 0.1026   |
| R²         | 0.788     | 0.763    |

As shown, the predictive performance of XGBoost2 is good but clearly lower than that of XGBoost1. This indicates that the algorithm captures only a portion of the “normal” population in this case. For this reason, a different threshold system was adopted, designed to detect more pronounced deviations than those identified by XGBoost1, namely:

- errors between 25% and 35% receive penalty level 1,

- errors between 35% and 45% receive penalty level 2, and

- errors exceeding 45% receive penalty level 3.

The penalties assigned by XGBoost2 were saved in the variable `W7_S3`. Their frequency distribution highlights how the certificates were classified according to the magnitude of their prediction errors (Table 6).

**Table 6.** Count of penalties generated by XGBoost2

| **0**           | **1**       | **2**      | **3**       |
|-----------------|-------------|------------|-------------|
| 1110074 (99.6%) | 3534 (3.2‰) | 445 (0.4‰) | 131 (0.12‰) |

The low Spearman correlation observed between `W6_S3` and `W7_S3` (ρ = 0.036, 95% CI 0.034–0.037) suggests that XGBoost1 and XGBoost2 capture distinct types of anomalies, each associated with different patterns among the explanatory variables. This indicates that considering both algorithms was worthwhile, as they provide complementary and non-overlapping information.

The contingency table of `W6_S3` and `W7_S3` (Table 7) highlights the degree of agreement between the penalty levels assigned to EPCs by XGBoost1 and XGBoost2.

**Table 7.** Cross-table of `W6_S3` and `W7_S3`

| **W6_S3** \\ **W7_S3** | **0**   | **1** | **2** | **3** |
|------------------------|---------|-------|-------|-------|
| **0**                  | 1099493 | 3352  | 402   | 81    |
| **1**                  | 7533    | 100   | 23    | 20    |
| **2**                  | 2552    | 66    | 12    | 17    |
| **3**                  | 496     | 16    | 8     | 13    |

**Figure 3.** Variable importance for all explanatory variables used in the XGBoost1 predictive algorithm, computed as mean decrease in accuracy. The figure ranks the predictors according to their relative contribution to the model, highlighting those most strongly associated with the non-renewable global energy performance index log<sub>10</sub>(EPgl,nren).

<img src="figures/figure-3.png" width="460" alt="Figure 3">

**Figure 4.** Variable importance for all explanatory variables used in the XGBoost2 predictive algorithm, computed as mean decrease in accuracy. The figure ranks the predictors according to their relative contribution to the model, highlighting those most strongly associated with the non-renewable global energy performance index log<sub>10</sub>(EPgl,nren).

<img src="figures/figure-4.png" width="460" alt="Figure 4">

## 6. Diagnostics Using Multivariable Machine Learning Methods

The fourth stage of the EPC quality assessment is based on two unsupervised machine learning methods, the Extended Isolation Forest (`W1_S4`) and the autoencoder (`W2_S4`): `Wtot_S4 = W1_S4 + W2_S4`.

### 6.1 Isolation Forests (`W1_S4`)

Anomaly detection aims to identify observations that deviate markedly from the general structure of the data, and that may therefore reflect measurement errors, rare events, or atypical behavior. In the context of EPCs, detecting such atypical records is essential to ensure data quality and to avoid biased analyses.

The Isolation Forest algorithm is an unsupervised ensemble algorithm specifically designed for anomaly detection. Its rationale differs from distance- or density-based methods. Isolation Forests operate by recursively partitioning the data space using random splits: observations that are easier to isolate (i.e., requiring fewer splits) are more likely to be anomalies. The method constructs an ensemble of randomized binary trees, and the average path length required to isolate each observation provides a quantitative measure of its degree of abnormality. Data points with shorter average path lengths are assigned higher anomaly scores. This approach is computationally efficient and well-suited for high-dimensional datasets.

In the present analysis, we employed the Extended Isolation Forest (EIF) algorithm, which generalizes the original Isolation Forest by using random hyperplanes rather than axis-aligned splits. This modification reduces the bias induced by feature axis orientation and improves the algorithm’s ability to detect anomalies in datasets with correlated or non-axis-aligned structures.

In our analysis, anomaly detection was conducted using the Extended Isolation Forest (EIF) algorithm on a feature space consisting of both continuous and categorical variables. Continuous variables included geometric characteristics, thermal performance indices, and energy carrier consumption measures, while categorical variables (such as climatic zone, certificate type, construction period, and certificate usage) were supplied to the model in their original form and automatically transformed into numerical encodings by the H2O framework for R during the conversion of the dataset using `as.h2o()`. By applying EIF to this mixed-variable representation, we identified records exhibiting atypical multivariate profiles, which were subsequently flagged for targeted review prior to downstream statistical analyses.

The Extended Isolation Forest model was fitted using the H2O implementation with the following settings:

- the number of trees was set to 200 (`ntrees` = 200),

- each tree was trained on a subsample of 65,536 observations (`sample_size` = 65536),

- the extension level was set to the maximum allowable value (`extension_level = p − 1`, where `p` is the number of input variables), enabling the use of fully general random hyperplanes rather than axis-aligned splits.

These parameter choices balance computational efficiency and stability of the anomaly score distribution while maximizing the algorithm’s ability to detect atypical multivariate patterns in mixed-type feature space.

Certificates with at least one missing value in the numeric input variables are not used to train the forest and do not receive an anomaly score: their `W1_S4` is missing and counts as 0 in the overall score. There are 19,134 such certificates, the same ones that the autoencoder excludes (Section 6.2); in 19,133 of them heating or domestic hot water is simulated and the software leaves some consumption items empty (see `W20_S2`). Complete cases are required because, in the H2O implementation, a record with a missing value fails the test that sends a record to the left branch of a node and therefore always goes to the right branch (method `computePathLength` of the class `CompressedIsolationTree`): all the certificates with missing values would receive the same anomaly score. Excluding them, rather than replacing the missing values with 0, keeps the Extended Isolation Forest consistent with the autoencoder. The value 999.99 recorded by `W21_S2` enters the model as 0 (Section 4).

**Figure 5.** Frequency distribution of the anomaly score computed using the Extended Isolation Forest algorithm for the 1,095,050 EPCs without missing values in the numeric input variables. The y-axis is shown on a logarithmic scale to enhance the visibility of the right tail. The vertical dashed lines indicate the threshold values used to define the penalty levels.

<img src="figures/figure-5.png" width="680" alt="Figure 5">

The distribution of the anomaly score generated by the Extended Isolation Forest is shown in Figure 5. The score was discretized into four intervals: \< 0.35, \[0.35, 0.40), \[0.40, 0.45), and ≥ 0.45, which were assigned penalty levels 0, 1, 2, and 3, respectively. Higher penalty levels correspond to increasingly atypical observations and therefore lower data reliability. The absolute and relative frequencies of these categories were 1,087,331 (99.3%), 5,522 (0.5%), 1,078 (0.1%), and 1,119 (0.1%) of the 1,095,050 scored certificates.

### 6.2 Autoencoder (`W2_S4`)

Autoencoders are neural network models designed to learn a compressed representation of multivariate data and to reconstruct the original input from this lower-dimensional encoding (Figure 6). When trained on a dataset that predominantly reflects regular or expected patterns, the autoencoder learns to reproduce such patterns efficiently, yielding low reconstruction error. Observations that diverge substantially from the learned structure (due to anomalous combinations of feature values or atypical relationships) result in higher reconstruction error, thereby distinguishing them from the majority of the data.

The use of autoencoders for outlier detection is particularly advantageous in high-dimensional settings, where traditional distance-based or threshold-based methods may suffer from reduced discriminative capacity. Autoencoders do not require pre-specified distributional assumptions and can capture complex, non-linear dependencies among variables. This makes them well-suited for identifying subtle deviations that would not be apparent using simpler diagnostic criteria.

In the context of the present analysis, the autoencoder was trained exclusively on the available data under the assumption that the majority of observations represent structurally consistent cases. The derived reconstruction error (or corresponding anomaly score) provides a continuous measure of deviation, which is subsequently stratified into ordinal anomaly categories to facilitate operational interpretation in subsequent analyses. This methodology enables systematic identification of observations that warrant further review or validation due to their atypical multivariate profiles.

**Figure 6.** Block diagram of an autoencoder. The encoder $`g_{\phi}`$ maps the input data X into a latent representation Z, which is then used by the decoder $`f_{\theta}`$ to reconstruct the original input as $`\widehat{X}`$. The model is trained by minimizing the reconstruction error $`{Err}_{recons}(\theta,\phi)`$ between X and $`\widehat{X}`$.

<img src="figures/figure-6.png" width="680" alt="Figure 6">

The autoencoder was trained on standardized input features (internal preprocessing enabled), ensuring that all variables contributed on a comparable scale. The network architecture consisted of a symmetric feed-forward structure with two encoding layers (64 and 32 units) and their mirrored decoding counterparts (32 and 64), using $`\text{ReLU}(x) = \max(0,x)`$ activation functions to capture non-linear relationships in the data. Regularization was provided through dropout (0.20) and batch normalization, which together help prevent overfitting and stabilize training dynamics. Model optimization was performed using the Adaptive Moment Estimation (Adam) algorithm (learning rate = 0.001) for 30 epochs with a batch size of 32. The resulting reconstruction error provided a continuous anomaly score, which was subsequently stratified into ordered anomaly categories for interpretability and further analytical use. Training requires complete cases: the 19,134 certificates with at least one missing value in the input variables are not scored, and their `W2_S4` counts as 0 in the overall score. The value 999.99 recorded by `W21_S2` enters the model as 0 (Section 4).

**Figure 7.** Frequency distribution of the reconstruction error computed using the Autoencoder algorithm for the 1,095,050 EPCs without missing values in the input variables. The y-axis is shown on a logarithmic scale to enhance the visibility of the right tail. The dashed lines indicate the thresholds applied for score assignment.

<img src="figures/figure-7.png" width="680" alt="Figure 7">

The distribution of the anomaly score produced by the autoencoder is reported in Figure 7. To support interpretation, the continuous score was partitioned into four ranges: \< 10, \[10, 13), \[13, 16), and ≥ 16, which were mapped to penalty levels 0, 1, 2, and 3. Increasing penalty levels indicate increasingly atypical multivariate profiles and, consequently, reduced reliability of the corresponding observations. The absolute (and relative) frequencies associated with these levels were: 1,063,092 (97.1%), 13,404 (1.2%), 4,368 (0.40%), and 14,186 (1.30%), respectively.

### 6.3 Distribution of the Overall Data Quality Score (`Wtot`)

The overall data quality score (`Wtot = Wtot_S1 + Wtot_S2 + Wtot_S3 + Wtot_S4`), which summarizes the quality level of the energy performance certificates within the data quality management system, was examined through its frequency distribution (Figure 8). In Figure 9 the y-axis is displayed on a logarithmic scale to enhance the visibility of less frequent values and to illustrate the full range of the distribution.

The stage scores are defined as follows: `Wtot_S1` is the sum of all the checks of the first stage, `W1_S1`–`W10_S1`, including those identified by a letter (`W4a_S1`–`W4l_S1`, `W5a_S1`–`W5c_S1`, `W8a_S1`–`W8g_S1`); `Wtot_S2` is the sum of `W1_S2`–`W12_S2` and, when they are included, of the five checks on software-generated values (`W20_S2`–`W24_S2`), while the recurrences `W30_S2` and `W31_S2` are not included; `Wtot_S3` is the sum of `W1_S3`–`W7_S3`; `Wtot_S4` is the sum of `W1_S4` and `W2_S4`, where a missing value counts as 0. Each check has weight 1, for a total of 52 checks. Figures 8 and 9 include the five checks on software-generated values. With these checks, 49.7% of the certificates have Wtot = 0 and 87.4% have Wtot ≤ 2 (mean 1.00, maximum 31); without them, the shares are 53.3% and 88.4% (mean 0.93, maximum 31).

A second summary is the number of active checks, $`N_{\mathrm{tot}}`$: the number of elementary checks that assign a penalty to the certificate, where an elementary check has one score, one system of thresholds and one penalty scheme. Some indicators combine several elementary checks, and their penalty is the sum of the penalties of these checks: for example, `W1_S1` combines the checks on missing, invalid and outlying values, `W2_S1` applies three similar checks to each consumption item, that is, to each energy carrier, and `W12_S2` assigns one point to each element of the section of recommended interventions that does not conform. In $`N_{\mathrm{tot}}`$, each elementary check with a penalty counts once, whatever the penalty, so that an indicator that combines several checks can count more than once. The count can be computed with the function `n_tests()` in `Additional_Functions.r`.

**Figure 8.** Histogram of the overall score (`Wtot = Wtot_S1 + Wtot_S2 + Wtot_S3 + Wtot_S4`), showing its frequency distribution in the study sample. The score includes the five checks on software-generated values.

<img src="figures/figure-8.png" width="680" alt="Figure 8">

**Figure 9.** Histogram of the overall score (`Wtot = Wtot_S1 + Wtot_S2 + Wtot_S3 + Wtot_S4`), showing its frequency distribution in the study sample. The y-axis is plotted on a logarithmic scale to improve the visibility of less frequent values and better illustrate the full range of the distribution. The score includes the five checks on software-generated values.

<img src="figures/figure-9.png" width="680" alt="Figure 9">

## References

W. S. Al Farizi, I. Hidayah and M. N. Rizal, Isolation Forest Based Anomaly Detection: A Systematic Literature Review, 2021 8th International Conference on Information Technology, Computer and Electrical Engineering (ICITACEE), Semarang, Indonesia, 2021, pp. 118-122, doi: 10.1109/ICITACEE53184.2021.9617498.

C.M. Bishop and H. Bishop (2023). Deep Learning. Foundations and Concepts. Springer Cham.

C. Buratti, M. Barbanera, and D. Palladino (2014). An original tool for checking energy performance and certification of buildings by means of Artificial Neural Networks. *Applied Energy*, 120, 125-132. doi: 10.1016/j.EPCnergy.2014.01.053

T. Chen, and C. Guestrin (2016). XGBoost: A Scalable Tree Boosting System. In Proceedings of the 22nd ACM SIGKDD International Conference on Knowledge Discovery and Data Mining (KDD ’16), pp. 785–794. Association for Computing Machinery, New York, NY, USA. doi: 10.1145/2939672.2939785

S. Hariri, M.C. Kind, and R.J. Brunner (2021). Extended Isolation Forest. IEEE Transactions on Knowledge & Data Engineering, 33 (4), 1479-1489. doi: 10.1109/TKDE.2019.2947676.

H. Lin, R. Zhang, and T. Tong (2025) When Tukey Meets Chauvenet: A New Boxplot Criterion for Outlier Detection, Journal of Computational and Graphical Statistics, DOI: 10.1080/10618600.2025.2520577

F. T. Liu, K. M. Ting, and Z.-H. Zhou (2008). Isolation forest. Proc. 8th IEEE Int. Conf. Data Mining, 413–422. doi: 10.1109/ICDM.2008.17.

U. Michelucci (2022). An Introduction to Autoencoders. arXiv e-prints https://arxiv.org/abs/2201.03898

Shmuel, A., Glickman, O., & Lazebnik, T. (2025). A comprehensive benchmark of machine and deep learning models on structured data for regression and classification. Neurocomputing, 655, 131337. doi: 10.1016/j.neucom.2025.131337

## Documentary sources

- DM 26/06/2015 (Gazzetta Ufficiale, Serie Generale n. 162 of 15 July 2015, Supplemento Ordinario n. 39: minimum requirements and national guidelines for the EPC)
- DDUO 2456/2017 (8 March 2017; main annex and Annex H), DDUO 18546/2019 (18 December 2019; main annex and Annexes B and H), DDUO 6480/2015 (Annex H) and DDUO 3254/2019 of the Lombardy Region
- DGR VIII/8745/2008 of the Lombardy Region and DPR 59/2009
- DM 5 July 1975 of the Ministry of Health
- DM 2 August 1969, n. 1072
- Lombardy Regional Law 12/2005, art. 63
- CENED+2 user manual (version of 15 October 2019, Modules C, E and F)
- CENED+2 release notes (versions 1.0.10, 1.1.0, 1.1.2, 1.1.3, 1.1.6, 1.1.9, 1.1.10, 1.1.11 and 1.1.12)
- Collection of FAQ of the CENED website (ARIA S.p.A., update of 16 March 2023)
- Aria S.p.A., Verifica parametri tecnici dell’APE (rev. 02 of 25 October 2023)
- FAQ of the Ministry of Economic Development on the EPC (FAQ 14)
- Agenzia delle Entrate, Statistiche catastali 2023
- Friuli Venezia Giulia Region, Errore frequente negli APE: oggetto dell’attestato/numero unità immobiliari (29 May 2025)
- Valle d’Aosta Region, Provvedimento dirigenziale 5302 of 12 October 2017
- UNI 10349-1
