# =============================================================================
# HRS Frailty Epidemiology 2026 — PHASE 7A-7B: Frailty Construction
# =============================================================================
# Builds:
#   1. Fried-like Frailty Phenotype (5 components)
#   2. Core Frailty Index (~21 deficits, all waves)
#   3. Extended Frailty Index (~28 deficits, waves 2+)
#
# Input:  cohort_merged_intermediate.rds
# Output: cohort_frailty.rds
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

# Helper: convert binary codes (1=yes, 0=no, missing=NA)
to_binary <- function(x) {
  x <- as_num(x)
  ifelse(x == 1, 1L, ifelse(x == 0, 0L, NA_integer_))
}

cat("=== Loading intermediate cohort ===\n")
cohort <- readRDS(file.path(project_root, "00_shared_cohort", "cohort_merged_intermediate.rds"))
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
# PART A: FRIED-LIKE FRAILTY PHENOTYPE
# =============================================================================
cat("\n========================================\n")
cat("PART A: FRIED-LIKE FRAILTY PHENOTYPE\n")
cat("========================================\n")

# --- A1. SHRINKING ----------------------------------------------------------
# Fried criterion: unintentional weight loss ≥10 lbs in past year OR BMI <18.5
# Since direct unintentional weight loss not available, use:
#   - Self-reported BMI <18.5 (underweight)
#   - Weight change between consecutive waves (proxy)

cat("\n--- A1. Shrinking ---\n")

cohort <- cohort %>%
  group_by(HHIDPN) %>%
  arrange(wave) %>%
  mutate(
    # Self-reported BMI
    bmi_val = as.numeric(bmi),

    # Shrinking criterion 1: BMI < 18.5
    shrinking_bmi = ifelse(!is.na(bmi_val) & bmi_val < 18.5, 1L,
                           ifelse(!is.na(bmi_val) & bmi_val >= 18.5, 0L, NA_integer_)),

    # Shrinking criterion 2: Weight loss ≥5 kg between waves
    weight_val = as.numeric(weight),
    prev_weight = lag(weight_val),
    weight_change = weight_val - prev_weight,
    shrinking_weightloss = ifelse(!is.na(weight_change) & weight_change <= -5, 1L,
                                  ifelse(!is.na(weight_change) & weight_change > -5, 0L, NA_integer_)),

    # Combined shrinking: either criterion
    shrinking = case_when(
      shrinking_bmi == 1 | shrinking_weightloss == 1 ~ 1L,
      shrinking_bmi == 0 & (is.na(shrinking_weightloss) | shrinking_weightloss == 0) ~ 0L,
      shrinking_bmi == 0 & shrinking_weightloss == 0 ~ 0L,
      TRUE ~ NA_integer_
    )
  ) %>%
  ungroup()

cat("  Shrinking: ", sum(cohort$shrinking == 1, na.rm=T), "yes / ",
    sum(cohort$shrinking == 0, na.rm=T), "no / ",
    sum(is.na(cohort$shrinking)), "missing\n")

# --- A2. WEAKNESS -----------------------------------------------------------
# Fried criterion: grip strength < gender-specific cutoffs
# Source: Harmonized only (waves 7-14)
# Cutoffs: Men <26 kg, Women <16 kg (Fried et al. 2001; standard)

cat("\n--- A2. Weakness ---\n")

# Use best grip: max of dominant hand trials
# Harmonized: r{w}rgrip1, r{w}rgrip2 (right), r{w}lgrip1, r{w}lgrip2 (left)
# Take the maximum of the two best attempts on the preferred/dominant hand

cohort <- cohort %>%
  mutate(
    # Best grip from Harmonized (prefer right hand for right-dominant)
    grip_r1 = as.numeric(rgrip1),
    grip_r2 = as.numeric(rgrip2),
    grip_l1 = as.numeric(lgrip1),
    grip_l2 = as.numeric(lgrip2),

    # Best grip attempt across both hands
    best_grip = pmax(
      pmax(grip_r1, grip_r2, na.rm = TRUE),
      pmax(grip_l1, grip_l2, na.rm = TRUE),
      na.rm = TRUE
    ),

    # Also use gripsum if available (Harmonized summary)
    grip_sum = as.numeric(gripsum),

    # Use best_grip if available, else gripsum
    grip_final = ifelse(!is.na(best_grip) & best_grip > 0, best_grip,
                        ifelse(!is.na(grip_sum) & grip_sum > 0, grip_sum, NA_real_)),

    # Gender for cutoffs
    is_male = ifelse(gender == "Male", 1L, 0L),

    # Weakness: gender-specific cutoffs (Fried et al. 2001)
    weakness = case_when(
      is_male == 1 & !is.na(grip_final) & grip_final < 26 ~ 1L,
      is_male == 0 & !is.na(grip_final) & grip_final < 16 ~ 1L,
      is_male == 1 & !is.na(grip_final) & grip_final >= 26 ~ 0L,
      is_male == 0 & !is.na(grip_final) & grip_final >= 16 ~ 0L,
      TRUE ~ NA_integer_
    )
  )

cat("  Weakness (with grip data): ", sum(cohort$weakness == 1, na.rm=T), "yes / ",
    sum(cohort$weakness == 0, na.rm=T), "no / ",
    sum(is.na(cohort$weakness)), "missing\n")

# --- A3. EXHAUSTION ---------------------------------------------------------
# Fried criterion: CES-D items "everything was an effort" or "could not get going"
# Response: 1=yes (most/all days), 0=no

cat("\n--- A3. Exhaustion ---\n")

cohort <- cohort %>%
  mutate(
    effort_val = suppressWarnings(to_binary(effort)),
    going_val  = suppressWarnings(to_binary(going)),

    # Exhaustion: affirmative on either item
    exhaustion = case_when(
      effort_val == 1 | going_val == 1 ~ 1L,
      effort_val == 0 & going_val == 0 ~ 0L,
      TRUE ~ NA_integer_
    )
  )

cat("  Exhaustion: ", sum(cohort$exhaustion == 1, na.rm=T), "yes / ",
    sum(cohort$exhaustion == 0, na.rm=T), "no / ",
    sum(is.na(cohort$exhaustion)), "missing\n")

# --- A4. SLOWNESS -----------------------------------------------------------
# Fried criterion: walking speed < gender- and height-specific cutoffs
# Source: RAND (all waves) + Harmonized (waves 7-15)
# Distance: 2.5 meters (standardized)
# Cutoffs: Men ≤173cm: <0.8 m/s; >173cm: <0.8 m/s
#           Women ≤159cm: <0.8 m/s; >159cm: <0.8 m/s
# Simplified: <0.8 m/s for all (commonly used in literature)

cat("\n--- A4. Slowness ---\n")

# Walk speed from RAND: walk1a = timed walk first attempt (adjusted)
# walksa = walk status (adjusted)
# We need the actual time, not just status
# In RAND, walk1a is the time in seconds for the first walk attempt

cohort <- cohort %>%
  mutate(
    # Walk time from RAND (seconds)
    walk_time_raw = as_num(walk1a),

    # Walk speed = distance / time (2.5 meters)
    walk_speed = ifelse(!is.na(walk_time_raw) & walk_time_raw > 0,
                        2.5 / walk_time_raw, NA_real_),

    # Also try walk1 (non-adjusted) if walk1a missing
    walk_time_raw2 = as_num(walk1),
    walk_speed2 = ifelse(!is.na(walk_time_raw2) & walk_time_raw2 > 0,
                         2.5 / walk_time_raw2, NA_real_),

    # Final walk speed: prefer adjusted, fallback to non-adjusted
    walk_speed_final = ifelse(!is.na(walk_speed) & walk_speed > 0, walk_speed,
                              ifelse(!is.na(walk_speed2) & walk_speed2 > 0, walk_speed2, NA_real_)),

    # Slowness: < 0.8 m/s (standard Fried cutoff; Guralnik et al. 1994)
    slowness = case_when(
      !is.na(walk_speed_final) & walk_speed_final < 0.8 ~ 1L,
      !is.na(walk_speed_final) & walk_speed_final >= 0.8 ~ 0L,
      TRUE ~ NA_integer_
    )
  )

cat("  Slowness (with walk data): ", sum(cohort$slowness == 1, na.rm=T), "yes / ",
    sum(cohort$slowness == 0, na.rm=T), "no / ",
    sum(is.na(cohort$slowness)), "missing\n")

# --- A5. LOW PHYSICAL ACTIVITY ----------------------------------------------
# Fried criterion: low physical activity
# Source: Harmonized only (waves 9-15): r{w}active
# Coding: 1=more active, 0=less active (depends on Harmonized coding)

cat("\n--- A5. Low Physical Activity ---\n")

cohort <- cohort %>%
  mutate(
    active_val = as_num(active),

    # Low activity: bottom tertile or specific threshold
    # Harmonized r{w}active: 1=low, 2=moderate, 3=vigorous (check coding)
    # For Fried: lowest category = low activity
    low_activity = case_when(
      !is.na(active_val) & active_val <= 1 ~ 1L,  # Low/inactive
      !is.na(active_val) & active_val > 1 ~ 0L,   # Moderate/vigorous
      TRUE ~ NA_integer_
    )
  )

cat("  Low activity: ", sum(cohort$low_activity == 1, na.rm=T), "yes / ",
    sum(cohort$low_activity == 0, na.rm=T), "no / ",
    sum(is.na(cohort$low_activity)), "missing\n")

# --- A6. COMBINED FRIED PHENOTYPE -------------------------------------------
cat("\n--- A6. Combined Fried Phenotype ---\n")

cohort <- cohort %>%
  mutate(
    # Count available components (0-5)
    fried_available = rowSums(cbind(
      !is.na(shrinking),
      !is.na(weakness),
      !is.na(exhaustion),
      !is.na(slowness),
      !is.na(low_activity)
    )),

    # Count positive components
    fried_positive = rowSums(cbind(
      shrinking == 1,
      weakness == 1,
      exhaustion == 1,
      slowness == 1,
      low_activity == 1
    ), na.rm = TRUE),

    # Fried phenotype classification
    # Requires at least 3 of 5 components (standard)
    # For our data, we'll classify based on available components
    fried_phenotype = case_when(
      fried_available >= 3 & fried_positive >= 3 ~ "frail",
      fried_available >= 3 & fried_positive >= 1 & fried_positive <= 2 ~ "prefrail",
      fried_available >= 3 & fried_positive == 0 ~ "robust",
      fried_available < 3 ~ NA_character_
    ),

    # Alternative: classify with all 5 available
    fried_full = case_when(
      !is.na(shrinking) & !is.na(weakness) & !is.na(exhaustion) &
        !is.na(slowness) & !is.na(low_activity) &
        (shrinking + weakness + exhaustion + slowness + low_activity) >= 3 ~ "frail",
      !is.na(shrinking) & !is.na(weakness) & !is.na(exhaustion) &
        !is.na(slowness) & !is.na(low_activity) &
        (shrinking + weakness + exhaustion + slowness + low_activity) >= 1 &
        (shrinking + weakness + exhaustion + slowness + low_activity) <= 2 ~ "prefrail",
      !is.na(shrinking) & !is.na(weakness) & !is.na(exhaustion) &
        !is.na(slowness) & !is.na(low_activity) &
        (shrinking + weakness + exhaustion + slowness + low_activity) == 0 ~ "robust",
      TRUE ~ NA_character_
    ),

    # Numeric: 0=robust, 1=prefrail, 2=frail
    fried_numeric = case_when(
      fried_phenotype == "robust" ~ 0L,
      fried_phenotype == "prefrail" ~ 1L,
      fried_phenotype == "frail" ~ 2L,
      TRUE ~ NA_integer_
    )
  )

cat("  Fried phenotype distribution:\n")
print(table(cohort$fried_phenotype, useNA = "ifany"))
cat("\n  Fried (full 5-component only):\n")
print(table(cohort$fried_full, useNA = "ifany"))

# =============================================================================
# PART B: FRAILTY INDEX (DEFICIT ACCUMULATION)
# =============================================================================
cat("\n========================================\n")
cat("PART B: FRAILTY INDEX\n")
cat("========================================\n")

# --- B1. CORE FI: ~21 deficits available across ALL waves (1-16) ------------
cat("\n--- B1. Core Frailty Index (~21 deficits) ---\n")

# Each deficit: 0 = absent, 1 = present
# Recode to 0/1 scale

cohort <- cohort %>%
  mutate(
    # Chronic diseases (RAND, all waves)
    fi_hypertension  = to_binary(hibpe),
    fi_diabetes      = to_binary(diabe),
    fi_cancer        = to_binary(cancre),
    fi_lung_disease  = to_binary(lunge),
    fi_heart_disease = to_binary(hearte),
    fi_stroke        = to_binary(stroke),
    fi_arthritis     = to_binary(arthre),
    fi_psychiatric   = to_binary(psyche),

    # ADL difficulties (RAND, all waves)
    fi_bath_difficulty  = case_when(
      as_num(bath) >= 1 ~ 1L,  # any difficulty (with or without help)
      as_num(bath) == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),
    fi_dress_difficulty = case_when(
      as_num(dress) >= 1 ~ 1L,
      as_num(dress) == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),
    fi_eat_difficulty   = case_when(
      as_num(eat) >= 1 ~ 1L,
      as_num(eat) == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Mobility (RAND, all waves)
    fi_walk_difficulty = case_when(
      as_num(walks) %in% c(2, 3) ~ 1L,  # refused/could not walk
      as_num(walks) == 1 ~ 0L,           # completed
      TRUE ~ NA_integer_
    ),
    fi_stoop_difficulty = case_when(
      as_num(stoop) >= 1 ~ 1L,
      as_num(stoop) == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),
    fi_lift_difficulty  = case_when(
      as_num(lift) >= 1 ~ 1L,
      as_num(lift) == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),
    fi_push_difficulty  = case_when(
      as_num(push) >= 1 ~ 1L,
      as_num(push) == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Cognition (RAND, all waves)
    fi_low_immediate_recall = case_when(
      !is.na(as_num(imrc)) & as_num(imrc) < 3 ~ 1L,
      !is.na(as_num(imrc)) & as_num(imrc) >= 3 ~ 0L,
      TRUE ~ NA_integer_
    ),
    fi_low_delayed_recall = case_when(
      !is.na(as_num(dlrc)) & as_num(dlrc) < 2 ~ 1L,
      !is.na(as_num(dlrc)) & as_num(dlrc) >= 2 ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Depression (RAND, all waves)
    fi_depression = case_when(
      !is.na(as_num(cesd)) & as_num(cesd) >= 3 ~ 1L,
      !is.na(as_num(cesd)) & as_num(cesd) < 3 ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Self-rated health (RAND, all waves)
    fi_poor_health = case_when(
      as_num(hlthlm) == 1 ~ 1L,  # health limits activities
      as_num(hlthlm) == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Smoking (RAND, all waves)
    fi_current_smoker = to_binary(smoken),

    # Heavy drinking (RAND, all waves)
    fi_heavy_drinking = case_when(
      as_num(drinkn) >= 14 ~ 1L,  # ≥14 drinks/week (heavy)
      as_num(drinkn) < 14 ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Pain (Harmonized, waves 1-15; use RAND proxy if available)
    fi_pain = case_when(
      !is.na(as_num(paina)) ~ ifelse(as_num(paina) == 1, 1L, 0L),
      !is.na(as_num(hlthlm)) ~ ifelse(as_num(hlthlm) == 1, 1L, 0L),
      TRUE ~ NA_integer_
    ),

    # Vision (Harmonized, all waves)
    fi_poor_vision = case_when(
      as_num(sight) >= 4 ~ 1L,  # fair or poor
      as_num(sight) < 4 ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Hearing (Harmonized, all waves)
    fi_poor_hearing = case_when(
      as_num(hearing) >= 4 ~ 1L,  # fair or poor
      as_num(hearing) < 4 ~ 0L,
      TRUE ~ NA_integer_
    )
  )

# Calculate core FI
core_fi_vars <- c(
  "fi_hypertension", "fi_diabetes", "fi_cancer", "fi_lung_disease",
  "fi_heart_disease", "fi_stroke", "fi_arthritis", "fi_psychiatric",
  "fi_bath_difficulty", "fi_dress_difficulty", "fi_eat_difficulty",
  "fi_walk_difficulty", "fi_stoop_difficulty", "fi_lift_difficulty", "fi_push_difficulty",
  "fi_low_immediate_recall", "fi_low_delayed_recall",
  "fi_depression", "fi_poor_health",
  "fi_current_smoker", "fi_heavy_drinking"
)

cohort <- cohort %>%
  rowwise() %>%
  mutate(
    fi_core_n_deficits = sum(!is.na(c_across(all_of(core_fi_vars)))),
    fi_core_sum = sum(c_across(all_of(core_fi_vars)), na.rm = TRUE),
    fi_core = ifelse(fi_core_n_deficits > 0,
                     fi_core_sum / fi_core_n_deficits, NA_real_)
  ) %>%
  ungroup()

cat("  Core FI deficits:", length(core_fi_vars), "\n")
cat("  Core FI summary:\n")
print(summary(cohort$fi_core))

# --- B2. EXTENDED FI: ~28 deficits (waves 2+) -------------------------------
cat("\n--- B2. Extended Frailty Index (~28 deficits) ---\n")

cohort <- cohort %>%
  mutate(
    # Additional ADL: chair stand (waves 2+)
    fi_chair_difficulty = case_when(
      as_num(chair) >= 1 ~ 1L,
      as_num(chair) == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Additional IADL (waves 2+)
    fi_money_difficulty = case_when(
      as_num(money) >= 1 ~ 1L,
      as_num(money) == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),
    fi_phone_difficulty = case_when(
      as_num(phone) >= 1 ~ 1L,
      as_num(phone) == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),

    # IADL meals and shopping (waves 3+)
    fi_meals_difficulty = case_when(
      !is.na(as_num(meals)) ~ ifelse(as_num(meals) >= 1, 1L, 0L),
      TRUE ~ NA_integer_
    ),
    fi_shop_difficulty = case_when(
      !is.na(as_num(shop)) ~ ifelse(as_num(shop) >= 1, 1L, 0L),
      TRUE ~ NA_integer_
    ),

    # Serial 7s (waves 2+)
    fi_low_ser7 = case_when(
      !is.na(as_num(ser7)) & as_num(ser7) < 3 ~ 1L,
      !is.na(as_num(ser7)) & as_num(ser7) >= 3 ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Joint problems (waves 2+)
    fi_joint_stoop = case_when(
      as_num(jstoop) >= 1 ~ 1L,
      as_num(jstoop) == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),
    fi_joint_lift = case_when(
      as_num(jlift) >= 1 ~ 1L,
      as_num(jlift) == 0 ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Sitting difficulty (all waves)
    fi_sit_difficulty = case_when(
      as_num(sit) >= 1 ~ 1L,
      as_num(sit) == 0 ~ 0L,
      TRUE ~ NA_integer_
    )
  )

ext_fi_vars <- c(core_fi_vars,
                 "fi_chair_difficulty",
                 "fi_money_difficulty", "fi_phone_difficulty",
                 "fi_meals_difficulty", "fi_shop_difficulty",
                 "fi_low_ser7",
                 "fi_joint_stoop", "fi_joint_lift",
                 "fi_sit_difficulty")

cohort <- cohort %>%
  rowwise() %>%
  mutate(
    fi_ext_n_deficits = sum(!is.na(c_across(all_of(ext_fi_vars)))),
    fi_ext_sum = sum(c_across(all_of(ext_fi_vars)), na.rm = TRUE),
    fi_ext = ifelse(fi_ext_n_deficits > 0,
                    fi_ext_sum / fi_ext_n_deficits, NA_real_)
  ) %>%
  ungroup()

cat("  Extended FI deficits:", length(ext_fi_vars), "\n")
cat("  Extended FI summary:\n")
print(summary(cohort$fi_ext))

# --- B3. FI CLASSIFICATION ---------------------------------------------------
cat("\n--- B3. FI Classification ---\n")

cohort <- cohort %>%
  mutate(
    # FI categories (Rockwood et al. standard thresholds)
    fi_category = case_when(
      fi_core < 0.08 ~ "robust",
      fi_core >= 0.08 & fi_core < 0.25 ~ "pre-frail",
      fi_core >= 0.25 & fi_core < 0.45 ~ "mildly frail",
      fi_core >= 0.45 & fi_core < 0.65 ~ "moderately frail",
      fi_core >= 0.65 ~ "severely frail",
      TRUE ~ NA_character_
    ),

    # Binary FI (≥0.25 = frail, standard cutoff)
    fi_binary = case_when(
      fi_core >= 0.25 ~ 1L,
      fi_core < 0.25 ~ 0L,
      TRUE ~ NA_integer_
    ),

    # Tertile-based for some analyses
    fi_tertile = ntile(fi_core, 3)
  )

cat("  FI category distribution:\n")
print(table(cohort$fi_category, useNA = "ifany"))

# --- Save frailty-constructed cohort ---
saveRDS(cohort, file.path(project_root, "00_shared_cohort", "cohort_frailty.rds"))

cat("\n=== Frailty construction complete ===\n")
cat("  Saved: cohort_frailty.rds\n")
cat("  Rows:", nrow(cohort), "\n")
cat("  Unique HHIDPN:", n_distinct(cohort$HHIDPN), "\n")
