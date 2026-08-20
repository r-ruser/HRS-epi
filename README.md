# Frailty Epidemiology in the Health and Retirement Study

## Twelve Emerging Causal and Advanced Epidemiologic Methods

---

## Project Overview

This project applies 12 advanced epidemiologic methods to study frailty among US older adults using the **Health and Retirement Study (HRS)**. The project addresses:

> How do behavioral, social, economic, psychological, chronic disease, and biological factors influence the incidence, progression, reversal, and mortality of frailty in US older adults, and what distinct causal quantities do different modern epidemiologic methods estimate?

---

## Data Source

- **Study:** Health and Retirement Study (HRS), USA
- **Data Root:** `E:/公共数据库/7国老年数据库/HRS_USA`
- **Primary Files:**
  - `randhrs1992_2022v1.dta` — RAND HRS Longitudinal File (19,880 variables, waves 1–16, 1992–2022)
  - `H_HRS_d.dta` — Harmonized HRS Version D (16,349 variables, waves 7–15)
- **Project Directory:** `E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS`

---

## Project Structure

```
HRS_FRAILTY_2026_METHODS/
│
├── 00_project_setup/          # Path configuration, R setup
├── 00_file_inventory/         # File audit results
├── 00_data_dictionary/        # Variable documentation, wave availability
├── 00_frailty_definition/     # Fried phenotype mapping, FI deficit dictionary
├── 00_shared_cohort/          # Shared datasets, exposure selection matrix
├── 00_shared_functions/       # Common R functions
├── 00_shared_DAG/             # Shared causal diagrams
├── 00_literature/             # Literature search results
│
├── 01_multi_study_data_fusion/
├── 02_negative_control_cerf/
├── 03_triply_robust_estimation/
├── 04_longitudinal_modified_treatment_policy/
├── 05_causal_meta_analysis/
├── 06_multiple_bias_analysis/
├── 07_cate_hte_causal_ml/
├── 08_causal_discovery_hte/
├── 09_constructed_iv_measurement_error/
├── 10_truncation_by_death/
├── 11_causal_gnn_digital_twin/
├── 12_living_dag/
│
├── FINAL_COMPARISON/          # Estimand matrix, feasibility matrix
├── MANUSCRIPT/                # Draft manuscript
└── README.md
```

---

## Methods Overview

| # | Method | Core Question | Key Estimand |
|---|--------|--------------|--------------|
| 01 | Multi-study Data Fusion | How to combine large-N questionnaire data with small-N objective measures? | Fused ATE |
| 02 | Negative-control CERF | What is the continuous causal exposure-response curve for frailty? | CERF(a) |
| 03 | Triply Robust Estimation | How to get consistent effect estimates under multiple model misspecification? | ATE (triply robust) |
| 04 | Longitudinal Modified Treatment Policy | What is the effect of sustained lifestyle improvement on frailty? | E[Y^d̄] |
| 05 | Causal Meta-analysis / Transportability | How do frailty effects transport across subpopulations? | Transported ATE |
| 06 | Multiple Bias Analysis | What is the joint effect of unmeasured confounding, attrition, and measurement error? | Bias-corrected ATE |
| 07 | CATE / HTE / Causal ML | Who benefits most from frailty prevention interventions? | CATE(X) |
| 08 | Causal Discovery + HTE | What are the causal pathways to frailty and who follows them? | Pathway-specific effects |
| 09 | Constructed IV + Measurement Error | How does measurement error bias frailty associations? | Corrected ATE |
| 10 | Truncation by Death | How does death truncate frailty observation? | Principal stratum estimand |
| 11 | Causal GNN / Digital Twin | Can we predict individual frailty trajectories under intervention? | Individual counterfactual |
| 12 | Living DAG | What is the evolving causal knowledge system for frailty? | Structural knowledge |

---

## Scientific Line

The 12 methods follow a coherent scientific progression:

```
Frailty measurement (01)
    ↓
Frailty determinants (02-03)
    ↓
Dynamic intervention (04)
    ↓
Missingness and bias robustness (05-06)
    ↓
Effect heterogeneity (07-08)
    ↓
Measurement and mechanisms (09)
    ↓
Frailty progression and death (10)
    ↓
Dynamic individualized modelling (11)
    ↓
Living causal knowledge system (12)
```

---

## Key Data Findings

### Available Data
- **RAND HRS:** 19,880 variables across 16 waves (1992–2022)
- **Harmonized HRS:** 16,349 variables including grip strength, walking speed, physical activity

### Frailty Definition
- **Fried-like phenotype:** Best achievable at waves 9–14 (2008–2018) with grip strength, walking speed, CES-D, physical activity
- **Core Frailty Index:** ~21 deficits available across all 16 waves (1992–2022)

### Limitations
- No raw HRS core files locally available
- No biomarker data
- Physical activity only in Harmonized (waves 9–15)
- Grip strength only in Harmonized (waves 7–14)

---

## Usage

### R Setup

```r
# Set data root (use forward slashes)
raw_data_root <- "E:/公共数据库/7国老年数据库/HRS_USA"

# Load RAND HRS
library(haven)
rand <- read_dta(file.path(raw_data_root, "randhrs1992_2022v1.dta"))

# Load Harmonized HRS
harm <- read_dta(file.path(raw_data_root, "H_HRS_d.dta"))
```

### Important Notes
- Always use forward slashes (`/`) in paths, not backslashes (`\`)
- The `HHIDPN` variable is the unique person identifier across files
- RAND variables use prefix `r{w}` (respondent) or `s{w}` (spouse) where `{w}` is wave number
- Harmonized variables use similar wave-numbered prefixes

---

## Status

- [x] PHASE 0–5: Data audit and feasibility assessment (2026-08-20)
- [ ] PHASE 6–8: Cohort construction and variable building
- [ ] PHASE 9–12: Method-specific analyses (12 methods)

---

## Contact

Project: HRS Frailty Epidemiology 2026 Methods Project
Generated: 2026-08-20
