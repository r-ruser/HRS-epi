# PHASE 0–5 Summary Report
## HRS Frailty Epidemiology 2026 Methods Project

**Report Date:** 2026-08-20
**Data Source:** Health and Retirement Study (HRS), USA
**Data Root:** `E:/公共数据库/7国老年数据库/HRS_USA`

---

## PHASE 0: Directory Access

**Status:** ✅ CONFIRMED

The directory `E:/公共数据库/7国老年数据库/HRS_USA` exists and is accessible.

---

## PHASE 1: Recursive File Scan

**Status:** ✅ COMPLETE

### Files Found (5 total)

| File | Size | Type | Readable |
|------|------|------|----------|
| `randhrs1992_2022v1.dta` | 1.7 GB | RAND HRS Longitudinal File | YES |
| `H_HRS_d.dta` | 816 MB | Harmonized HRS Version D | YES |
| `randhrs1992_2022v1.pdf` | 3.1 MB | RAND codebook | YES |
| `Harmonized HRS D 1992-2021.pdf` | 6.2 MB | Harmonized codebook | YES |
| `H_HRS_long.do` | 8.4 MB | Stata do file (Harmonized creation) | YES |

### Key Finding
Only **2 data files** are available locally. The raw HRS core files, tracker, exit interview, biomarker files, and psychosocial questionnaire files referenced in the Harmonized do file are **NOT locally available**.

---

## PHASE 2: Module Identification

**Status:** ✅ COMPLETE

| Module | Status | Source |
|--------|--------|--------|
| RAND HRS Longitudinal File | ✅ AVAILABLE | `randhrs1992_2022v1.dta` |
| RAND HRS Detailed Imputations | ❌ NOT_AVAILABLE_LOCALLY | Referenced in do file only |
| HRS Core files | ❌ NOT_AVAILABLE_LOCALLY | Referenced in do file only |
| Tracker file | ❌ NOT_AVAILABLE_LOCALLY | Referenced in do file only |
| Exit interview | ❌ NOT_AVAILABLE_LOCALLY | Not found |
| Biomarker data | ❌ NOT_AVAILABLE_LOCALLY | Not found |
| Physical Measures | ⚠️ PARTIAL | Embedded in RAND (pm variables) and Harmonized |
| Psychosocial Questionnaire | ⚠️ PARTIAL | Embedded in Harmonized (loneliness, sleep) |
| Harmonized HRS | ✅ AVAILABLE | `H_HRS_d.dta` (Version D) |
| Cross-wave files | ❌ NOT_AVAILABLE_LOCALLY | Not found |
| Cognition files | ⚠️ PARTIAL | Embedded in RAND main file |
| Health Care and Insurance | ❌ NOT_AVAILABLE_LOCALLY | Not found |
| Employment | ⚠️ PARTIAL | Embedded in RAND |
| Family | ❌ NOT_AVAILABLE_LOCALLY | Not found |
| Income and Assets | ⚠️ PARTIAL | Embedded in RAND (household level) |
| Childhood / Life History | ❌ NOT_AVAILABLE_LOCALLY | Referenced in do file only |
| Genotype / polygenic score | ❌ NOT_AVAILABLE_LOCALLY | Not found |
| Venous Blood Study | ❌ NOT_AVAILABLE_LOCALLY | Not found |

---

## PHASE 3: Frailty-Related Variable Audit

### 3.1 Fried-like Phenotype Components

#### Shrinking
- **Self-reported weight:** Available all waves (RAND `r{w}weight`)
- **Self-reported BMI:** Available all waves (RAND `r{w}bmi`)
- **Measured weight/BMI:** Available waves 8–16 in RAND (`r{w}pmwght`, `r{w}pmbmi`) and waves 7–14 in Harmonized (`r{w}mweight`, `r{w}mbmi`)
- **Unintended weight loss:** Proxy available (`r{w}iunwc`), but NOT a direct Fried shrinking measure
- **Status:** PROXY_AVAILABLE — Cannot directly measure Fried shrinking without unintentional weight loss question

#### Weakness
- **Grip strength:** Available in Harmonized ONLY (waves 7–14): `r{w}lgrip1`, `r{w}rgrip1` (trial 1/2, left/right), `r{w}gripsum` (sum), `r{w}griprsta` (position), `r{w}gripref` (refusal), `r{w}gripsft` (soft grip)
- **NOT in RAND main file**
- **Status:** AVAILABLE (Harmonized, waves 7–14 only)

#### Exhaustion
- **CES-D "effort" item:** Available all waves (RAND `r{w}effort`)
- **CES-D "going" item:** Available all waves (RAND `r{w}going`)
- **CES-D total score:** Available all waves (RAND `r{w}cesd`)
- **Status:** ✅ AVAILABLE (all waves)

#### Slowness
- **Timed walk:** Available all waves (RAND `r{w}walks`, `r{w}walk1`, `r{w}walkr`)
- **Walk completion/timing/aid:** Available waves 7–15 (Harmonized: `r{w}walkcomp`, `r{w}walkflr`, `r{w}walkaid`)
- **Distance:** 2.5 meters (standardized across waves)
- **Status:** ✅ AVAILABLE (all waves)

#### Low Physical Activity
- **Physical activity composite:** Available waves 9–15 ONLY in Harmonized (`r{w}active`)
- **NOT in RAND main file**
- **Exercise walking:** Available waves 11–14 (Harmonized `r{w}walkex`, `r{w}walkexmn`)
- **Status:** PROXY_AVAILABLE (limited waves; Harmonized only)

### 3.2 Frailty Index Deficits

**Total candidate deficits identified:** 50

**Domains covered:**
- Chronic diseases: 8 (hypertension, diabetes, cancer, lung disease, heart disease, stroke, arthritis, psychiatric)
- ADL: 4 (bathing, dressing, eating, chair stand)
- IADL: 4 (money, phone, meals, shopping)
- Mobility: 7 (walk test, stoop, lift, sit, push, joint stoop, joint lift)
- Cognition: 5 (immediate recall, delayed recall, serial 7s, vocabulary, total score)
- Depression: 2 (CES-D total, depressed feeling)
- Self-rated health: 1 (health limits activities)
- Sensory: 2 (vision, hearing)
- Pain: 2 (any pain, pain level)
- Sleep: 1 (extreme sleep duration)
- BMI: 2 (measured, self-reported)
- Health behaviors: 2 (smoking, heavy drinking)
- Breathing: 2 (breathing difficulty, shortness of breath)
- Treatment: 6 (diabetes, heart, stroke, arthritis, lung, psychiatric treatment)
- Walking aid: 1
- Balance: 1

**Longitudinal FI candidate:** ~30 deficits available across all major waves (core longitudinal FI)

---

## PHASE 4: Frailty Definition Assessment

### 4.1 Fried-like Phenotype

| Component | Status | Available Waves | Source | Notes |
|-----------|--------|----------------|--------|-------|
| Shrinking | PROXY_AVAILABLE | 1–16 | RAND | No direct unintentional weight loss variable; weight change + BMI available |
| Weakness | AVAILABLE | 7–14 | Harmonized | Grip strength (dominant hand, best trial); NOT in RAND |
| Exhaustion | AVAILABLE | 1–16 | RAND | CES-D items "effort" and "could not get going" |
| Slowness | AVAILABLE | 1–16 | RAND/Harmonized | Timed walk 2.5m; speed = distance/time |
| Low activity | PROXY_AVAILABLE | 9–15 | Harmonized | Physical activity composite; NOT in RAND |

**Best achievable Fried-like phenotype:** Waves 9–14 (6 waves) with all 4 core components available

**Alternative:** Use self-reported weight change as shrinking proxy, enabling waves 7–8 and 15

### 4.2 Frailty Index

**Core longitudinal FI (deficits available in ALL waves 1–16):**
- 8 chronic diseases
- 3 ADL items (bath, dress, eat)
- 4 mobility items (walk, stoop, lift, push)
- 1 self-rated health
- 2 cognition items (immediate recall, delayed recall)
- 1 CES-D depression
- 2 smoking/drinking
- **Total: ~21 core deficits** available across all waves

**Extended FI (waves 2–16, adding):**
- +4 IADL items (money, phone, meals, shopping)
- +1 chair stand
- +1 joint stoop/lift
- +1 serial 7s
- **Total: ~28 deficits**

**Maximum FI (waves 7–14, adding physical measures subsample):**
- +grip strength, measured BMI, vision, hearing, pain, breathing, walking aid, treatment indicators
- **Total: ~40–45 deficits** (but smaller N due to physical measures subsample)

**Recommendation:** Use **core longitudinal FI (~21 deficits)** for primary analyses; extended FI for sensitivity

---

## PHASE 5: Recommendations

### 5.1 Recommended Primary Frailty Definition

**Primary:** Modified Fried-like phenotype using:
- **Shrinking:** Self-reported weight loss ≥10 lbs between waves OR BMI <18.5 (proxy)
- **Weakness:** Grip strength below gender-specific cutoffs (Harmonized, waves 7–14)
- **Exhaustion:** CES-D items "effort" or "could not get going" (RAND, all waves)
- **Slowness:** Walking speed < gender-and-height-specific cutoffs (RAND/Harmonized, all waves)
- **Low activity:** Physical activity composite below threshold (Harmonized, waves 9–15)

**Best wave range for complete Fried-like phenotype:** Waves 9–14 (2008–2018)

### 5.2 Recommended Sensitivity Frailty Definition

**Sensitivity 1:** Core Frailty Index (~21 deficits, waves 1–16)
- Continuous measure (0–1 scale)
- More stable than categorical Fried phenotype
- Available across all waves

**Sensitivity 2:** Extended Frailty Index (~28 deficits, waves 2–16)
- Adds IADL and additional mobility items
- Slightly better coverage

### 5.3 Best Waves for Longitudinal Analysis

| Analysis Type | Recommended Waves | Rationale |
|---------------|-------------------|-----------|
| Fried-like phenotype | 9–14 (2008–2018) | All 5 components available |
| Core longitudinal FI | 1–16 (1992–2022) | ~21 deficits consistent across all waves |
| Grip strength analyses | 7–14 (2004–2018) | Physical measures subsample |
| Physical activity analyses | 9–15 (2008–2020) | Harmonized only |
| Mortality analyses | 1–16 (1992–2022) | Exit wave and death timing in RAND |
| Multi-wave dynamic analyses | 7–14 (2004–2018) | Best overlap of objective + subjective measures |

### 5.4 Frailty Transitions Possible

| Transition | Feasibility | Wave Range |
|------------|-------------|------------|
| Robust → Prefrail → Frail (Fried) | FEASIBLE | 9–14 |
| Frail → Prefrail → Robust (reversal) | FEASIBLE | 9–14 |
| FI progression (ΔFI) | FEASIBLE | 1–16 |
| Frailty trajectory (multigroup) | FEASIBLE | 1–16 |
| Frailty → Death trajectory | FEASIBLE | 1–16 |
| Frailty → Disability | FEASIBLE | 1–16 |

### 5.5 Mortality Connection

**Status:** ✅ FEASIBLE
- RAND provides exit wave (`r{w}pexit`) and death timing
- `rexitwv` indicates exit wave
- `repldeath` / `rexpdeath` indicate last known alive / exit type
- Mortality can be connected to frailty status at any wave

### 5.6 Top 5 Candidate Primary Exposures

| Rank | Exposure | Rationale |
|------|----------|-----------|
| 1 | **Physical activity** | Core Fried component; modifiable; strong evidence base; but limited to waves 9–15 |
| 2 | **Walking speed** | Fried slowness; objective; available all waves; both exposure and outcome |
| 3 | **Depression (CES-D)** | Available all waves; both exposure and FI component; strong frailty link |
| 4 | **Cognition** | Available most waves; both exposure and FI component; dementia-frailty nexus |
| 5 | **Wealth/income** | Available all waves; social determinant; policy-relevant |

**Recommended primary exposure:** **Physical activity** (if analyses restricted to waves 9–15) or **Walking speed** (if all waves needed)

### 5.7 12-Method Feasibility Matrix

| Method | HRS Real-Data Feasibility | Main Frailty Question | Required Modules | Simulation Needed | Main Concern |
|--------|--------------------------|----------------------|------------------|-------------------|--------------|
| 01 Multi-study Data Fusion | READY_WITH_LIMITATION | Fusing RAND (large N) with Harmonized (objective measures) | RAND + Harmonized | NO | Selection into physical measures subsample; N for subsample |
| 02 Negative-control CERF | READY | Continuous exposure-response for frailty | RAND + Harmonized | POSSIBLE | Negative control identification; functional form sensitivity |
| 03 Triply Robust Estimation | READY | Triple robust effect estimation | RAND + Harmonized | NO | Nuisance model specification; weight stability |
| 04 Longitudinal Modified Treatment Policy | READY | Sustained dynamic intervention effects | RAND + Harmonized | NO | Multi-wave positivity; computational intensity |
| 05 Causal Meta-analysis | READY_WITH_LIMITATION | Transportability across subpopulations | RAND + Harmonized | NO | Single cohort; subgroup independence |
| 06 Multiple Bias Analysis | READY | Joint bias correction | RAND + Harmonized | NO | Bias parameter elicitation; Monte Carlo error |
| 07 CATE / HTE / Causal ML | READY | Heterogeneous treatment effects | RAND + Harmonized | NO | Sample size for subgroups; overlap; CATE calibration |
| 08 Causal Discovery + HTE | READY_WITH_LIMITATION | Causal pathway discovery | RAND + Harmonized | POSSIBLE | Edge orientation uncertainty; temporal constraints |
| 09 Constructed IV + Measurement Error | READY_WITH_LIMITATION | Measurement error correction | RAND + Harmonized | POSSIBLE | Instrument validity; exclusion restriction |
| 10 Truncation by Death | READY | Frailty-death semi-competing risks | RAND + Harmonized | NO | Principal stratum assumptions; multi-state complexity |
| 11 Causal GNN / Digital Twin | READY_WITH_LIMITATION | Individual trajectory prediction | RAND + Harmonized | LIKELY | GNN architecture; causal vs prediction distinction |
| 12 Living DAG | READY | Causal knowledge system | RAND + Harmonized | NO | Literature synthesis; edge evidence grading |

---

## Critical Limitations

1. **No raw HRS core files** — All analyses limited to RAND and Harmonized derivatives
2. **No biomarker data** — Cannot construct biomarker-based FI or inflammatory exposure measures
3. **No exit interview** — Mortality information is limited to timing, not detailed cause-specific
4. **Physical activity limited to waves 9–15** — Primary exposure restricted to 6 waves
5. **Grip strength limited to waves 7–14** — Physical measures subsample only
6. **Fried phenotype best at waves 9–14** — 6 waves of complete measurement
7. **Self-reported measures** — Many variables are self-reported; measurement error concerns

## Recommendations for Data Acquisition

To strengthen this project, the following data files should be obtained:
1. **HRS Core files** (e.g., health status, cognition, psychosocial) — for richer variable detail
2. **Biomarker data** — for inflammatory/metabolic FI components
3. **Tracker file** — for detailed mortality and tracking information
4. **Exit interview** — for cause-of-death and end-of-life information
5. **Physical measures file** — for complete physical assessment data
