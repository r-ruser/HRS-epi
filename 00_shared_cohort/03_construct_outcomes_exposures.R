# =============================================================================
# HRS Frailty Epidemiology 2026 — PHASE 7C-7D: Outcomes & Exposures
# =============================================================================
# Builds:
#   1. Frailty outcomes (incidence, progression, reversal, transitions, trajectory)
#   2. Exposures (physical activity, walking speed, depression, cognition, etc.)
#   3. Covariates (demographics, SES, health behaviors)
#   4. Final shared longitudinal dataset
#
# Input:  cohort_frailty.rds
# Output: hrs_frailty_long.rds, cohort_diagnostics.rds
# =============================================================================

library(dplyr)
library(tidyr)

project_root <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"

# Helper: robust numeric conversion (handles haven_labelled, labelled, factor, character)
as_num <- function(x) {
  if (is.null(x)) return(rep(NA_real_, 1))
  if (inherits(x, "haven_labelled") || inherits(x, "labelled")) {
    attrs <- attributes(x)
    x <- unclass(x)
    if (!is.null(attrs[["labels"]])) attr(x, "labels") <- NULL
    if (!is.null(attrs[["class"]])) attr(x, "class") <- NULL
    return(as.numeric(x))
  } else if (is.factor(x) || is.character(x)) {
    return(suppressWarnings(as.numeric(as.character(x))))
  } else {
    return(suppressWarnings(as.numeric(x)))
  }
}

to_binary <- function(x) {
  x <- as_num(x)
  ifelse(x == 1, 1L, ifelse(x == 0, 0L, NA_integer_))
}

cat("=== Loading frailty cohort ===\n")
cohort <- readRDS(file.path(project_root, "00_shared_cohort", "cohort_frailty.rds"))
cat("  Loaded:", nrow(cohort), "rows,", n_distinct(cohort$HHIDPN), "individuals\n")

# Convert all haven_labelled columns to numeric
cat("  Converting haven_labelled columns...\n")
haven_cols <- sapply(cohort, function(x) inherits(x, "haven_labelled") || inherits(x, "labelled"))
if (any(haven_cols)) {
  for (col in names(cohort)[haven_cols]) {
    cohort[[col]] <- as_num(cohort[[col]])
  }
  cat("  Converted", sum(haven_cols), "haven_labelled columns\n")
}

# =============================================================================
# PART C: FRAILTY OUTCOMES
# =============================================================================
cat("\n========================================\n")
cat("PART C: FRAILTY OUTCOMES\n")
cat("========================================\n")

# --- C1. INCIDENT FRAILTY ---------------------------------------------------
# non-frail at time t → frail at time t+1

cat("\n--- C1. Incident Frailty ---\n")

cohort <- cohort %>%
  group_by(HHIDPN) %>%
  arrange(wave) %>%
  mutate(
    # Next wave's Fried phenotype
    fried_next = lead(fried_phenotype, 1),
    fried_numeric_next = lead(fried_numeric, 1),
    fi_core_next = lead(fi_core, 1),

    # Incident frailty (Fried): robust/prefrail → frail
    incident_frailty_fried = case_when(
      fried_phenotype %in% c("robust", "prefrail") & fried_next == "frail" ~ 1L,
      fried_phenotype %in% c("robust", "prefrail") & fried_next %in% c("robust", "prefrail") ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Incident frailty (FI): FI <0.25 → FI ≥0.25
    incident_frailty_fi = case_when(
      fi_core < 0.25 & fi_core_next >= 0.25 ~ 1L,
      fi_core < 0.25 & fi_core_next < 0.25 ~ 0L,
      TRUE ~ NA_integer_
    )
  ) %>%
  ungroup()

cat("  Incident frailty (Fried):", sum(cohort$incident_frailty_fried == 1, na.rm=T), "cases\n")
cat("  Incident frailty (FI):", sum(cohort$incident_frailty_fi == 1, na.rm=T), "cases\n")

# --- C2. FRAILTY PROGRESSION -------------------------------------------------
# robust → prefrail, prefrail → frail

cat("\n--- C2. Frailty Progression ---\n")

cohort <- cohort %>%
  group_by(HHIDPN) %>%
  arrange(wave) %>%
  mutate(
    # Progression (Fried)
    fried_progression = case_when(
      fried_phenotype == "robust" & fried_next == "prefrail" ~ "robust_to_prefrail",
      fried_phenotype == "robust" & fried_next == "frail" ~ "robust_to_frail",
      fried_phenotype == "prefrail" & fried_next == "frail" ~ "prefrail_to_frail",
      fried_phenotype == "robust" & fried_next == "robust" ~ "stable_robust",
      fried_phenotype == "prefrail" & fried_next == "prefrail" ~ "stable_prefrail",
      fried_phenotype == "frail" & fried_next == "frail" ~ "stable_frail",
      TRUE ~ NA_character_
    ),

    # Binary progression indicator
    fried_progressed = case_when(
      fried_progression %in% c("robust_to_prefrail", "robust_to_frail",
                               "prefrail_to_frail") ~ 1L,
      fried_progression %in% c("stable_robust", "stable_prefrail",
                               "stable_frail") ~ 0L,
      TRUE ~ NA_integer_
    ),

    # FI progression (continuous)
    fi_progression = fi_core_next - fi_core
  ) %>%
  ungroup()

cat("  Fried progression distribution:\n")
print(table(cohort$fried_progression, useNA = "ifany"))

# --- C3. FRAILTY REVERSAL / RECOVERY ----------------------------------------
# frail → prefrail, prefrail → robust

cat("\n--- C3. Frailty Reversal ---\n")

cohort <- cohort %>%
  group_by(HHIDPN) %>%
  arrange(wave) %>%
  mutate(
    fried_reversal = case_when(
      fried_phenotype == "frail" & fried_next == "prefrail" ~ "frail_to_prefrail",
      fried_phenotype == "frail" & fried_next == "robust" ~ "frail_to_robust",
      fried_phenotype == "prefrail" & fried_next == "robust" ~ "prefrail_to_robust",
      TRUE ~ NA_character_
    ),

    fried_recovered = case_when(
      fried_reversal %in% c("frail_to_prefrail", "frail_to_robust",
                            "prefrail_to_robust") ~ 1L,
      TRUE ~ 0L
    ),

    fi_reversal = case_when(
      fi_core >= 0.25 & fi_core_next < 0.25 ~ 1L,
      fi_core >= 0.25 & fi_core_next >= 0.25 ~ 0L,
      TRUE ~ NA_integer_
    )
  ) %>%
  ungroup()

cat("  Fried reversal distribution:\n")
print(table(cohort$fried_reversal, useNA = "ifany"))

# --- C4. FRAILTY-DEATH TRAJECTORY -------------------------------------------
# States: robust, prefrail, frail, dead

cat("\n--- C4. Frailty-Death Trajectory ---\n")

cohort <- cohort %>%
  group_by(HHIDPN) %>%
  arrange(wave) %>%
  mutate(
    # Exit wave indicator (from RAND pexit)
    exit_wave = as.numeric(pexit),

    # Death between waves
    # If exit_wave == current wave, person died before/during this wave interview
    died_this_wave = case_when(
      !is.na(exit_wave) & exit_wave == wave ~ 1L,
      TRUE ~ 0L
    ),

    # Died after this wave but before next
    died_after = case_when(
      !is.na(exit_wave) & exit_wave > wave & exit_wave <= lead(wave, 1) ~ 1L,
      TRUE ~ 0L
    ),

    # Combined death indicator
    death_next = case_when(
      died_this_wave == 1 | died_after == 1 ~ 1L,
      TRUE ~ 0L
    ),

    # Trajectory state (including death)
    trajectory_state = case_when(
      fried_phenotype == "robust" ~ "robust",
      fried_phenotype == "prefrail" ~ "prefrail",
      fried_phenotype == "frail" ~ "frail",
      TRUE ~ NA_character_
    ),

    # Next state (including death as absorbing state)
    trajectory_next = case_when(
      death_next == 1 ~ "dead",
      TRUE ~ fried_next
    ),

    # Trajectory transition
    trajectory_transition = ifelse(
      is.na(trajectory_state) | is.na(trajectory_next),
      NA_character_,
      paste0(trajectory_state, "_to_", trajectory_next)
    )
  ) %>%
  ungroup()

cat("  Deaths observed:", sum(cohort$died_this_wave == 1, na.rm=T), "\n")
cat("  Trajectory transitions:\n")
print(table(cohort$trajectory_transition, useNA = "ifany"))

# --- C5. FRAILTY-FREE SURVIVAL ----------------------------------------------
cat("\n--- C5. Frailty-Free Survival ---\n")

cohort <- cohort %>%
  group_by(HHIDPN) %>%
  arrange(wave) %>%
  mutate(
    # Time to first frailty (from baseline)
    first_frailty_wave = min(wave[fried_phenotype == "frail"], na.rm = TRUE),
    first_frailty_wave = ifelse(is.infinite(first_frailty_wave), NA, first_frailty_wave),

    # Time to first frailty event (incidence)
    frailty_free = case_when(
      wave < first_frailty_wave | is.na(first_frailty_wave) ~ 1L,
      wave >= first_frailty_wave ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Waves at risk (before first frailty or censoring)
    waves_at_risk = ifelse(!is.na(first_frailty_wave),
                           first_frailty_wave - min(wave, na.rm = TRUE),
                           max(wave, na.rm = TRUE) - min(wave, na.rm = TRUE))
  ) %>%
  ungroup()

# =============================================================================
# PART D: EXPOSURES AND COVARIATES
# =============================================================================
cat("\n========================================\n")
cat("PART D: EXPOSURES AND COVARIATES\n")
cat("========================================\n")

# --- D1. PRIMARY EXPOSURES --------------------------------------------------
cat("\n--- D1. Primary Exposures ---\n")

cohort <- cohort %>%
  mutate(
    # Physical activity (Harmonized, waves 9-15)
    exposure_physical_activity = as_num(active),

    # Walking speed (RAND, all waves)
    exposure_walk_speed = walk_speed_final,

    # Depression (RAND CES-D, all waves)
    exposure_depression = as_num(cesd),

    # Cognition total score (RAND, waves 3+)
    exposure_cognition = as_num(cogtot),

    # BMI (self-reported, all waves)
    exposure_bmi = as_num(bmi),

    # Measured BMI (physical measures subsample)
    exposure_measured_bmi = as_num(mbmi),

    # Wealth (household total, all waves)
    # Wealth: h_atotb not available in current merge; set to NA
    exposure_wealth = NA_real_,

    # Income (individual earnings, all waves)
    exposure_income = as_num(iearn)
  )

cat("  Physical activity:", sum(!is.na(cohort$exposure_physical_activity)), "obs\n")
cat("  Walking speed:", sum(!is.na(cohort$exposure_walk_speed)), "obs\n")
cat("  Depression:", sum(!is.na(cohort$exposure_depression)), "obs\n")
cat("  Cognition:", sum(!is.na(cohort$exposure_cognition)), "obs\n")

# --- D2. COVARIATES ---------------------------------------------------------
cat("\n--- D2. Covariates ---\n")

cohort <- cohort %>%
  mutate(
    # Demographics (time-invariant)
    age_centered = age - 65,  # centered at 65
    female = ifelse(gender == "Male", 0L, 1L),
    black = ifelse(racem == "Black", 1L, 0L),
    hispan = ifelse(hispan == "Hispanic", 1L, 0L),
    education = as.numeric(educ_years),

    # Marital status (time-varying)
    married = case_when(
      as_num(mstat) %in% c(1, 2) ~ 1L,  # married/partnered
      as_num(mstat) %in% c(3, 4, 5, 6, 7) ~ 0L,  # separated/divorced/widowed/never
      TRUE ~ NA_integer_
    ),

    # Smoking (time-varying)
    current_smoker = to_binary(smoken),
    ever_smoker = to_binary(smokev),

    # Alcohol (time-varying)
    current_drinker = case_when(
      as_num(drink) == 1 ~ 1L,
      as_num(drink) == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Employment (time-varying)
    currently_working = case_when(
      as_num(work) == 1 ~ 1L,
      as_num(work) == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Chronic disease count
    chronic_disease_count = rowSums(cbind(
      to_binary(hibpe), to_binary(diabe), to_binary(cancre),
      to_binary(lunge), to_binary(hearte), to_binary(stroke),
      to_binary(arthre), to_binary(psyche)
    ), na.rm = TRUE),

    # Multimorbidity (≥2 chronic diseases)
    multimorbidity = ifelse(chronic_disease_count >= 2, 1L, 0L),

    # ADL count
    adl_count = rowSums(cbind(
      case_when(as.numeric(bath) >= 1 ~ 1, TRUE ~ 0),
      case_when(as.numeric(dress) >= 1 ~ 1, TRUE ~ 0),
      case_when(as.numeric(eat) >= 1 ~ 1, TRUE ~ 0)
    ), na.rm = TRUE),

    # IADL count
    iadl_count = rowSums(cbind(
      case_when(as.numeric(money) >= 1 ~ 1, TRUE ~ 0),
      case_when(as.numeric(phone) >= 1 ~ 1, TRUE ~ 0),
      case_when(!is.na(as.numeric(meals)) ~ ifelse(as.numeric(meals) >= 1, 1, 0), TRUE ~ 0),
      case_when(!is.na(as.numeric(shop)) ~ ifelse(as.numeric(shop) >= 1, 1, 0), TRUE ~ 0)
    ), na.rm = TRUE),

    # Region (RAND)
    census_region = as_num(cenreg)
  )

# --- D3. SURVEY WEIGHTS -----------------------------------------------------
# Core FI variable names (needed for final variable selection)
core_fi_vars <- c(
  "fi_hypertension", "fi_diabetes", "fi_cancer", "fi_lung_disease",
  "fi_heart_disease", "fi_stroke", "fi_arthritis", "fi_psychiatric",
  "fi_bath_difficulty", "fi_dress_difficulty", "fi_eat_difficulty",
  "fi_walk_difficulty", "fi_stoop_difficulty", "fi_lift_difficulty", "fi_push_difficulty",
  "fi_low_immediate_recall", "fi_low_delayed_recall",
  "fi_depression", "fi_poor_health",
  "fi_current_smoker", "fi_heavy_drinking"
)
cat("\n--- D3. Survey Weights ---\n")

# RAND provides person-level weights
# We'll include them but note they're for population-level inference
cohort <- cohort %>%
  mutate(
    # Use RAND respondent weight if available
    # This would need to be extracted per wave - simplified here
    weight_respondent = NA_real_  # Placeholder; extract per wave in analysis scripts
  )

# =============================================================================
# FINAL: SELECT AND SAVE SHARED DATASET
# =============================================================================
cat("\n========================================\n")
cat("FINAL: SHARED LONGITUDINAL DATASET\n")
cat("========================================\n")

# Select final variables
final_vars <- c(
  # Identifiers
  "HHIDPN", "wave", "interview_year",

  # Demographics
  "age", "age_centered", "gender", "female",
  "racem", "black", "hispan", "educ_years", "education",

  # Fried phenotype
  "shrinking", "weakness", "exhaustion", "slowness", "low_activity",
  "grip_final", "walk_speed_final",
  "fried_phenotype", "fried_numeric", "fried_available", "fried_positive",

  # Frailty Index
  "fi_core", "fi_ext", "fi_binary", "fi_category",
  "fi_core_n_deficits", "fi_core_sum",

  # Core FI deficit variables
  core_fi_vars,

  # Outcomes
  "fried_next", "fried_numeric_next",
  "incident_frailty_fried", "incident_frailty_fi",
  "fried_progression", "fried_progressed",
  "fi_progression",
  "fried_reversal", "fried_recovered", "fi_reversal",
  "trajectory_state", "trajectory_next", "trajectory_transition",
  "death_next", "died_this_wave",
  "frailty_free", "first_frailty_wave", "waves_at_risk",

  # Exposures
  "exposure_physical_activity", "exposure_walk_speed",
  "exposure_depression", "exposure_cognition",
  "exposure_bmi", "exposure_measured_bmi",
  "exposure_wealth", "exposure_income",

  # Covariates
  "married", "current_smoker", "ever_smoker",
  "current_drinker", "currently_working",
  "chronic_disease_count", "multimorbidity",
  "adl_count", "iadl_count",
  "census_region",

  # Survey weights
  "weight_respondent"
)

# Keep only variables that exist
final_vars <- final_vars[final_vars %in% names(cohort)]

hrs_frailty_long <- cohort %>%
  select(all_of(final_vars))

cat("  Final dataset dimensions:", nrow(hrs_frailty_long), "x", ncol(hrs_frailty_long), "\n")
cat("  Unique individuals:", n_distinct(hrs_frailty_long$HHIDPN), "\n")
cat("  Waves:", paste(sort(unique(hrs_frailty_long$wave)), collapse = ", "), "\n")

# Save
saveRDS(hrs_frailty_long, file.path(project_root, "00_shared_cohort", "hrs_frailty_long.rds"))

# =============================================================================
# DIAGNOSTICS
# =============================================================================
cat("\n========================================\n")
cat("DIAGNOSTICS\n")
cat("========================================\n")

diagnostics <- list()

# Sample size by wave
diagnostics$sample_by_wave <- hrs_frailty_long %>%
  group_by(wave, interview_year) %>%
  summarise(
    n = n(),
    n_individuals = n_distinct(HHIDPN),
    pct_female = mean(female, na.rm = TRUE) * 100,
    mean_age = mean(age, na.rm = TRUE),
    .groups = "drop"
  )

cat("\n--- Sample Size by Wave ---\n")
print(diagnostics$sample_by_wave)

# Fried phenotype by wave
diagnostics$fried_by_wave <- hrs_frailty_long %>%
  filter(!is.na(fried_phenotype)) %>%
  group_by(wave) %>%
  summarise(
    n = n(),
    n_robust = sum(fried_phenotype == "robust"),
    n_prefrail = sum(fried_phenotype == "prefrail"),
    n_frail = sum(fried_phenotype == "frail"),
    pct_frail = mean(fried_phenotype == "frail") * 100,
    .groups = "drop"
  )

cat("\n--- Fried Phenotype by Wave ---\n")
print(diagnostics$fried_by_wave)

# FI distribution by wave
diagnostics$fi_by_wave <- hrs_frailty_long %>%
  filter(!is.na(fi_core)) %>%
  group_by(wave) %>%
  summarise(
    n = n(),
    mean_fi = mean(fi_core),
    sd_fi = sd(fi_core),
    median_fi = median(fi_core),
    pct_frail_fi = mean(fi_binary == 1) * 100,
    .groups = "drop"
  )

cat("\n--- Frailty Index by Wave ---\n")
print(diagnostics$fi_by_wave)

# Missing data summary
diagnostics$missing_summary <- hrs_frailty_long %>%
  summarise(
    across(c(fried_phenotype, fi_core,
             exposure_physical_activity, exposure_walk_speed,
             exposure_depression, exposure_cognition,
             exposure_bmi, exposure_wealth),
           ~sum(is.na(.)) / n() * 100)
  )

cat("\n--- Missing Data (%) ---\n")
print(diagnostics$missing_summary)

# Transitions
diagnostics$transitions <- hrs_frailty_long %>%
  filter(!is.na(fried_progression)) %>%
  count(fried_progression) %>%
  mutate(pct = n / sum(n) * 100)

cat("\n--- Fried Transitions ---\n")
print(diagnostics$transitions)

# Save diagnostics
saveRDS(diagnostics, file.path(project_root, "00_shared_cohort", "cohort_diagnostics.rds"))

cat("\n========================================\n")
cat("PHASE 6-8 COMPLETE\n")
cat("========================================\n")
cat("  Output files:\n")
cat("    - 00_shared_cohort/hrs_frailty_long.rds\n")
cat("    - 00_shared_cohort/cohort_diagnostics.rds\n")
cat("    - 00_shared_cohort/fried_component_mapping.csv (created earlier)\n")
cat("    - 00_shared_cohort/FI_DEFICIT_DICTIONARY.csv (created earlier)\n")
cat("    - 00_shared_cohort/EXPOSURE_SELECTION_MATRIX.csv (created earlier)\n")
