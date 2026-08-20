# HRS File Inventory — Local Audit

**Audit Date:** 2026-08-20
**Data Root:** `E:/公共数据库/7国老年数据库/HRS_USA`

---

## Summary

| Item | Count |
|------|-------|
| Total files | 5 |
| Data files (.dta) | 2 |
| Documentation (.pdf) | 2 |
| Code files (.do) | 1 |
| Total size | ~2.5 GB |

---

## Files Found

### 1. `randhrs1992_2022v1.dta` (1.7 GB)

- **Dataset:** RAND HRS Longitudinal File (Version 1, 1992–2022)
- **Variables:** 19,880
- **Waves:** 1–16 (1992–2022)
- **Content:**
  - Demographics (age, sex, race/ethnicity, education)
  - Health status (chronic diseases: hypertension, diabetes, cancer, lung disease, heart disease, stroke, arthritis, psychiatric disorders)
  - ADL (bathing, dressing, eating, transferring)
  - IADL (phone, money, meals, shopping)
  - Mobility limitations (walking, sitting, stooping, lifting, pushing)
  - Cognition (immediate/delayed recall, serial 7s, vocabulary, total score)
  - Depression (CES-D items: effort, sadness, sleep, happiness, going, lonely)
  - Weight, BMI (self-reported and physical measures subsample)
  - Walking speed (timed walk, all waves)
  - Physical measures subsample (height, weight, BMI, waist — waves 8–16)
  - Income, earnings, SSI, SSDI
  - Household wealth (housing, IRA, bonds, stocks, total)
  - Smoking, alcohol
  - Employment status, work limitations
  - Marital status, children
  - Mortality (exit wave, death timing)
  - Region, urban/rural
  - Survey weights

### 2. `H_HRS_d.dta` (816 MB)

- **Dataset:** Harmonized HRS Version D (1992–2021)
- **Variables:** 16,349
- **Waves:** 7–15 (covering HRS waves 1–15)
- **Content (in addition to RAND):**
  - **Grip strength** (left/right, trial 1/2, sum, dominant hand) — waves 7–14
  - **Timed walk** (completion, timing, floor contact, aid use) — waves 7–15
  - **Physical activity** (composite activity variable) — waves 9–15
  - **Measured weight/BMI** (physical measures subsample)
  - **CES-D depression** (treatment, individual items)
  - **Loneliness** (UCLA Loneliness Scale items) — waves 8–15
  - **Pain** (frequency, level, any pain, treatment) — waves 1–15
  - **Vision** (self-rated, difficulty, near/far) — waves 1–15
  - **Hearing** (self-rated, aid use, audiometry) — waves 1–15
  - **Chronic disease treatment** (diabetes, stroke, arthritis, heart, lung, psychiatric)
  - **Cancer staging** — waves 3–15
  - **Diabetes staging** — waves 7–15
  - **Employment** (current work, disability, job summary)
  - **Sleep duration** (hours, quality) — waves 11–15
  - **ADL/IADL** (5-item ADL, 4-item IADL, total counts, help needed)
  - **Walking aids** (walker, cane, wheelchair)
  - **Breathing difficulty** — waves 3–15
  - **Household wealth components** (housing, IRA, bonds, stocks, total)
  - **Mortality** (cause of death, child death)
  - **Household identifiers** (HHID, PN, HHIDPN)

### 3. `randhrs1992_2022v1.pdf` (3.1 MB)

- RAND HRS codebook (PDF)

### 4. `Harmonized HRS D 1992-2021.pdf` (6.2 MB)

- Harmonized HRS codebook (PDF)

### 5. `H_HRS_long.do` (8.4 MB)

- Stata do file for creating Harmonized HRS from raw HRS core files
- References many raw HRS files (core, tracker, exit, etc.) that are **NOT locally available**

---

## Key ID Variables

| Variable | Description | Source |
|----------|-------------|--------|
| `HHIDPN` | Combined household-person ID | Both files |
| `HHID` | Household ID | Harmonized |
| `PN` | Person number | Harmonized |

---

## Modules NOT Locally Available

The following HRS data modules are referenced in the Harmonized do file but **do NOT exist locally**:

| Module | Status | Notes |
|--------|--------|-------|
| HRS Core files (e.g., hd92f1b.dta, h94f1a.dta, etc.) | NOT_AVAILABLE_LOCALLY | Referenced in H_HRS_long.do |
| Tracker file (trk2020tr_r.dta) | NOT_AVAILABLE_LOCALLY | Referenced in H_HRS_long.do |
| Exit interview | NOT_AVAILABLE_LOCALLY | Not found |
| Biomarker data | NOT_AVAILABLE_LOCALLY | Not found |
| Physical Measures (separate file) | NOT_AVAILABLE_LOCALLY | Partially in RAND as pm variables |
| Psychosocial Questionnaire | NOT_AVAILABLE_LOCALLY | Partially in Harmonized (loneliness, sleep) |
| RAND Detailed Imputations | NOT_AVAILABLE_LOCALLY | Referenced in do file |
| RAND Family files | NOT_AVAILABLE_LOCALLY | Referenced in do file |
| Cross-wave Cognition file | NOT_AVAILABLE_LOCALLY | Cognition in main RAND file |
| Genotype / polygenic score | NOT_AVAILABLE_LOCALLY | Not found |
| Venous Blood Study | NOT_AVAILABLE_LOCALLY | Not found |
| Childhood / Life History | NOT_AVAILABLE_LOCALLY | Referenced in do file (lhms files) |
| Harmonized HRS (separate from D version) | NOT_AVAILABLE_LOCALLY | We have the D version |

---

## Critical Notes

1. **No raw HRS core files** — All analyses must use RAND and/or Harmonized files
2. **No exit interview file** — Mortality information comes from RAND (exit wave, death timing)
3. **No separate biomarker file** — Biomarker subsample variables embedded in RAND/Physical measures
4. **Physical activity** — Only available in Harmonized file (waves 9–15), NOT in RAND main file
5. **Grip strength** — Only in Harmonized file (waves 7–14)
6. **Walking speed** — Available in both RAND (all waves) and Harmonized (waves 7–15)
