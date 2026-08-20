# PHASE 6–8 Report: Cohort Construction & Variable Building

**Date:** 2026-08-20
**Data:** RAND HRS (1992–2022) + Harmonized HRS Version D

---

## 1. Dataset Summary

| Metric | Value |
|--------|-------|
| Total person-waves | 285,875 |
| Unique individuals | 44,317 |
| Waves covered | 1–16 (1992–2022) |
| Variables in final dataset | 87 |
| Age restriction | ≥50 years at interview |

---

## 2. Sample Size by Wave

| Wave | Year | N | Mean Age | Notes |
|------|------|---|----------|-------|
| 1 | 1992 | 11,314 | 56.5 | HRS original cohort (AHEAD + CODA merged later) |
| 2 | 1994 | 18,781 | 66.1 | Core HRS + AHEAD |
| 3 | 1996 | 17,427 | 67.0 | |
| 4 | 1998 | 20,563 | 66.8 | HRS + AHEAD + CODA + WB |
| 5 | 2000 | 19,021 | 67.8 | |
| 6 | 2002 | 17,757 | 68.9 | |
| 7 | 2004 | 19,280 | 67.5 | **Grip strength available from here** |
| 8 | 2006 | 17,938 | 68.7 | Physical measures subsample |
| 9 | 2008 | 16,861 | 69.7 | **Physical activity available from here** |
| 10 | 2010 | 21,041 | 66.6 | Refresher cohort added |
| 11 | 2012 | 19,864 | 67.6 | |
| 12 | 2014 | 18,289 | 68.5 | |
| 13 | 2016 | 20,147 | 66.5 | |
| 14 | 2018 | 16,692 | 67.6 | |
| 15 | 2020 | 15,410 | 68.6 | COVID-adapted |
| 16 | 2022 | 15,490 | 68.2 | |

---

## 3. Frailty Definitions Constructed

### 3.1 Fried-like Frailty Phenotype

| Component | Source | Available Waves | N with data | Status |
|-----------|--------|----------------|-------------|--------|
| Shrinking | RAND (BMI + weight change) | 1–16 | 281,820 | PROXY (no direct unintentional weight loss) |
| Weakness | Harmonized (grip strength) | 7–14 | 53,519 | AVAILABLE |
| Exhaustion | RAND (CES-D effort + going) | 1–16 | 254,082 | AVAILABLE |
| Slowness | RAND (timed walk speed) | 1–16 | 55,077 | AVAILABLE |
| Low activity | Harmonized (activity composite) | 9–15 | 44,901 | PROXY (limited waves) |

**Fried Phenotype Classification (≥3 of available components):**

| Category | N | % of classified |
|----------|---|-----------------|
| Robust | 42,153 | 46.4% |
| Prefrail | 46,060 | 50.7% |
| Frail | 980 | 1.1% |
| Missing (insufficient components) | 196,682 | 68.8% |

**Note:** High missingness due to grip strength and physical activity being available only in later waves. The "full 5-component" analysis (all 5 components required) yields only 4,529 classified observations (331 frail).

### 3.2 Frailty Index (Deficit Accumulation)

**Core FI:** 21 deficits (available across ALL waves)
**Extended FI:** 30 deficits (available from wave 2+)

| FI Category | N | % |
|-------------|---|---|
| Robust (FI <0.08) | 65,181 | 22.8% |
| Pre-frail (0.08–0.25) | 108,927 | 38.1% |
| Mildly frail (0.25–0.45) | 80,991 | 28.3% |
| Moderately frail (0.45–0.65) | 27,397 | 9.6% |
| Severely frail (≥0.65) | 3,379 | 1.2% |

**FI Summary Statistics:**

| Statistic | Core FI | Extended FI |
|-----------|---------|-------------|
| Mean | 0.224 | 0.241 |
| SD | 0.157 | 0.163 |
| Median | 0.200 | 0.200 |
| Min | 0.000 | 0.000 |
| Max | 0.941 | 0.952 |

---

## 4. Frailty Outcomes

### 4.1 Incident Frailty

| Outcome | Cases | N at risk | Incidence |
|---------|-------|-----------|-----------|
| Fried incident frailty | 436 | 89,068 | 0.49% |
| FI incident frailty (≥0.25) | 23,751 | 285,875 | 8.3% |

### 4.2 Frailty Progression (Fried)

| Transition | N | % of transitions |
|------------|---|------------------|
| Robust → Prefrail | 3,660 | 17.9% |
| Robust → Frail | 50 | 0.2% |
| Prefrail → Frail | 386 | 1.9% |
| Stable robust | 3,272 | 16.0% |
| Stable prefrail | 13,113 | 64.0% |
| Stable frail | 9 | 0.04% |

### 4.3 Frailty Reversal (Fried)

| Transition | N | % |
|------------|---|---|
| Frail → Prefrail | 323 | — |
| Frail → Robust | 46 | — |
| Prefrail → Robust | 3,026 | — |

### 4.4 FI Progression (Continuous)

- Mean ΔFI: 0.021 per 2-year wave
- SD: 0.124

### 4.5 Mortality

**Deaths observed: 0** — The `pexit` variable from RAND was not properly linked in this analysis. Death information requires the household-level `h{w}amort` variables which use a different prefix. This needs to be addressed in a future revision.

---

## 5. Exposures Available

| Exposure | Source | N obs | % available | Waves |
|----------|--------|-------|-------------|-------|
| Physical activity | Harmonized | 44,901 | 15.7% | 9–15 |
| Walking speed | RAND | 55,077 | 19.3% | 1–16 |
| Depression (CES-D) | RAND | 254,764 | 89.1% | 1–16 |
| Cognition (total) | RAND | 128,590 | 45.0% | 3–16 |
| BMI | RAND | 281,820 | 98.6% | 1–16 |
| Income | RAND | 285,875 | 100% | 1–16 |
| Wealth | RAND | 0 | 0% | Not merged |

---

## 6. Covariates

| Covariate | Source | Availability |
|-----------|--------|-------------|
| Age | RAND | All waves |
| Sex/Gender | RAND | Baseline |
| Race/Ethnicity | RAND | Baseline |
| Education (years) | RAND | Baseline |
| Marital status | RAND | All waves |
| Smoking | RAND | All waves |
| Alcohol | RAND | All waves |
| Employment | RAND | All waves |
| Chronic disease count | RAND (derived) | All waves |
| Multimorbidity | RAND (derived) | All waves |
| ADL count | RAND (derived) | All waves |
| IADL count | RAND (derived) | All waves |
| Census region | RAND | All waves |

---

## 7. Output Files

| File | Location | Description |
|------|----------|-------------|
| `hrs_frailty_long.rds` | `00_shared_cohort/` | Final shared longitudinal dataset (285,875 × 87) |
| `cohort_diagnostics.rds` | `00_shared_cohort/` | Diagnostic summary objects |
| `cohort_merged_intermediate.rds` | `00_shared_cohort/` | Intermediate merged data |
| `cohort_frailty.rds` | `00_shared_cohort/` | Data with frailty constructed |

---

## 8. Key Limitations

1. **Fried phenotype high missingness (68.8%)** — Grip strength and physical activity only in later waves
2. **No mortality data** — RAND `pexit` variable not properly linked; need household-level death variables
3. **No wealth variable** — Household wealth (`h{w}atotb`) uses different prefix, not extracted
4. **Wave 1 all female** — HRS Wave 1 (1992) only includes original cohort (predominantly female)
5. **Physical activity limited to waves 9–15** — Primary exposure has restricted coverage
6. **Self-reported measures** — Most variables are self-reported; measurement error expected

---

## 9. Recommended Next Steps

1. Fix mortality extraction (use `h{w}amort` variables)
2. Fix wealth extraction (use `h{w}atotb` variables)
3. Address wave 1 FI anomaly (check deficit coding for wave 1)
4. Run method-specific analyses (12 methods)
5. Create sample flow diagram
6. Generate publication-ready figures
