# =============================================================================
# HRS Frailty Epidemiology 2026 — PHASE 6-8: Cohort Construction
# =============================================================================
# This script merges RAND and Harmonized HRS data, constructs frailty
# definitions (Fried-like phenotype + Frailty Index), outcomes, exposures,
# and produces the shared longitudinal analytical dataset.
#
# Input:  randhrs1992_2022v1.dta, H_HRS_d.dta
# Output: hrs_frailty_long.rds, cohort_diagnostics.rds
# =============================================================================

# --- 0. Setup ---------------------------------------------------------------
library(haven)
library(dplyr)
library(tidyr)
library(purrr)
library(labelled)
library(here)

# Paths (use forward slashes)
raw_data_root <- "E:/公共数据库/7国老年数据库/HRS_USA"
project_root  <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"

cat("=== Loading RAND HRS ===\n")
rand <- read_dta(file.path(raw_data_root, "randhrs1992_2022v1.dta"),
                 col_select = starts_with("hhidpn") |
                   starts_with("ragender") | starts_with("raracem") |
                   starts_with("rahispan") | starts_with("raedyrs") |
                   starts_with("raedegrm") |
                   # Wave-specific respondent variables
                   matches("^r[0-9]+(mstat|iwstat|iwmid|agey_b|agey_e)$") |
                   matches("^r[0-9]+(weight|bmi|pmbmi|pmwght)$") |
                   matches("^r[0-9]+(hibpe|diabe|cancre|lunge|hearte|stroke|arthre|psyche)$") |
                   matches("^r[0-9]+(bath|dress|eat|chair|stoop|lift|push|sit)$") |
                   matches("^r[0-9]+(money|phone|meals|shop)$") |
                   matches("^r[0-9]+(walks|walk1|walkr|walksa|walk1a|walkra)$") |
                   matches("^r[0-9]+(effort|going|depres|fsad|whappy|sleepr|cesd|cesdm)$") |
                   matches("^r[0-9]+(imrc|dlrc|ser7|vocab|cogtot|cog27)$") |
                   matches("^r[0-9]+(smoken|smokev)$") |
                   matches("^r[0-9]+(drink|drinkd|drinkn)$") |
                   matches("^r[0-9]+(hlthlm)$") |
                   matches("^r[0-9]+(jstoop|jlift)$") |
                   matches("^r[0-9]+(work|work2|iearn|issdi)$") |
                   matches("^r[0-9]+(mobila|mobilw)$") |
                   matches("^r[0-9]+(pexit|exitwv)$") |
                   matches("^h[0-9]+(atotb|ahous)$") |
                   matches("^r[0-9]+(cenreg|urbrur)$") |
                   matches("^r[0-9]+(hlprun)$"))

cat("  RAND dimensions:", nrow(rand), "x", ncol(rand), "\n")

cat("=== Loading Harmonized HRS ===\n")
harm <- read_dta(file.path(raw_data_root, "H_HRS_d.dta"),
                 col_select = starts_with("hhidpn") |
                   # Grip strength
                   matches("^r[0-9]+(lgrip|rgrip|gripsum|gripcomp|griprsta|gripref|gripsft|gripequp|gripothr)$") |
                   # Walk test
                   matches("^r[0-9]+(walkcomp|walkflr|walkaid|walksft|walkref|walktryu|walkequp|walkothr|walkdir)$") |
                   # Physical activity
                   matches("^r[0-9]+(active|afwalk|walkex|walkexmn)$") |
                   # Measured weight/BMI
                   matches("^r[0-9]+(mweight|mbmi|mbmicat)$") |
                   # CES-D / depression
                   matches("^r[0-9]+(rxdepres|pfsad|slfsad)$") |
                   # ADL / IADL
                   matches("^r[0-9]+(adlfive|adltot6|iadlfour|iadltot)$") |
                   # Breathing
                   matches("^r[0-9]+(breath|sbreath|rxbreath)$") |
                   # Pain
                   matches("^r[0-9]+(painfr|painlv|paina|rxpain)$") |
                   # Vision / hearing
                   matches("^r[0-9]+(sight|dsight|nsight|hearing|hearaid|hear_l|hear_r|hearcomp|hearsft|hearref|heartryu|hearequp|hearothr)$") |
                   # Sleep
                   matches("^r[0-9]+(drsleeptm)$") |
                   # Loneliness
                   matches("^r[0-9]+(unfriend|ydlonely)$") |
                   # Social
                   matches("^r[0-9]+(lhchild)$") |
                   # Treatment
                   matches("^r[0-9]+(rxdiab|rxheart|rxstrok|rxarthr|rxlung|rxpsych|trpsych)$") |
                   # Cancer/stroke staging
                   matches("^r[0-9]+(reccancr|recstrok|cancrst|diagdiab)$") |
                   # Employment
                   matches("^r[0-9]+(dcwork|jobsum|workfast)$") |
                   # Weights
                   matches("^r[0-9]+(nwtresp|scwtresp)$") |
                   # Inwave
                   matches("^inw[0-9]+(pm|sc)$"))

cat("  Harmonized dimensions:", nrow(harm), "x", ncol(harm), "\n")

# --- 1. Reshape RAND to Long Format ----------------------------------------
cat("\n=== Reshaping RAND to long format ===\n")

# HRS wave mapping: wave 1=1992, 2=1994, ..., 16=2022
wave_years <- data.frame(
  wave = 1:16,
  interview_year = c(1992, 1994, 1996, 1998, 2000, 2002, 2004, 2006,
                     2008, 2010, 2012, 2014, 2016, 2018, 2020, 2022)
)

# Function to extract wave-specific variables
extract_wave_vars <- function(data, wave_num, var_patterns) {
  # For each pattern, find the variable for this wave
  result <- tibble(HHIDPN = data$hhidpn)
  for (pattern in var_patterns) {
    # RAND uses r{w}varname format
    var_name <- paste0("r", wave_num, pattern)
    if (var_name %in% names(data)) {
      result[[pattern]] <- data[[var_name]]
    } else {
      result[[pattern]] <- NA
    }
  }
  result$wave <- wave_num
  result
}

# Variables to extract per wave
rand_vars <- c(
  "mstat", "iwstat", "iwmid",
  "agey_b", "weight", "bmi", "pmbmi", "pmwght",
  "hibpe", "diabe", "cancre", "lunge", "hearte", "stroke", "arthre", "psyche",
  "bath", "dress", "eat", "chair", "stoop", "lift", "push", "sit",
  "money", "phone", "meals", "shop",
  "walks", "walk1", "walkr", "walksa", "walk1a", "walkra",
  "effort", "going", "depres", "fsad", "whappy", "sleepr", "cesd", "cesdm",
  "imrc", "dlrc", "ser7", "vocab", "cogtot", "cog27",
  "smoken", "smokev",
  "drink", "drinkd", "drinkn",
  "hlthlm",
  "jstoop", "jlift",
  "work", "work2", "iearn", "issdi",
  "mobila", "mobilw",
  "pexit", "exitwv",
  "cenreg", "urbrur",
  "hlprun"
)

# Extract each wave
rand_long <- map_dfr(1:16, function(w) {
  extract_wave_vars(rand, w, rand_vars)
})

# Add interview year
rand_long <- rand_long %>%
  left_join(wave_years, by = "wave")

# Add baseline demographics (time-invariant)
rand_base <- rand %>%
  transmute(
    HHIDPN = hhidpn,
    gender = labelled::to_factor(ragender),
    racem  = labelled::to_factor(raracem),
    hispan = labelled::to_factor(rahispan),
    educ_years = raedyrs
  )

rand_long <- rand_long %>%
  left_join(rand_base, by = "HHIDPN")

cat("  RAND long format:", nrow(rand_long), "rows,", ncol(rand_long), "cols\n")

# --- 2. Reshape Harmonized to Long Format -----------------------------------
cat("\n=== Reshaping Harmonized to long format ===\n")

# Harmonized waves: r7-r15 correspond to HRS waves 7-15
# But Harmonized wave numbers differ from RAND wave numbers
# Harmonized wave 7 = RAND wave 7 = 2004, ..., Harmonized wave 15 = RAND wave 15 = 2020
# The Harmonized file uses r7-r15 where 7=wave7, 8=wave8, etc.

extract_harm_vars <- function(data, wave_num, var_patterns) {
  result <- tibble(HHIDPN = data$hhidpn)
  for (pattern in var_patterns) {
    var_name <- paste0("r", wave_num, pattern)
    if (var_name %in% names(data)) {
      result[[pattern]] <- data[[var_name]]
    } else {
      result[[pattern]] <- NA
    }
  }
  result$harm_wave <- wave_num
  result
}

harm_vars <- c(
  # Grip
  "lgrip1", "lgrip2", "rgrip1", "rgrip2", "gripsum", "gripcomp",
  "griprsta", "gripref", "gripsft", "gripequp", "gripothr",
  # Walk
  "walkcomp", "walkflr", "walkaid", "walksft", "walkref",
  "walktryu", "walkequp", "walkothr", "walkdir",
  # Activity
  "active", "afwalk", "walkex", "walkexmn",
  # Measured BMI
  "mweight", "mbmi", "mbmicat",
  # Depression
  "rxdepres", "pfsad", "slfsad",
  # ADL/IADL
  "adlfive", "adltot6", "iadlfour", "iadltot_h",
  # Breathing
  "breath", "sbreath", "rxbreath",
  # Pain
  "painfr", "painlv", "paina", "rxpain",
  # Sensory
  "sight", "dsight", "nsight", "hearing", "hearaid",
  # Sleep
  "drsleeptm",
  # Loneliness
  "unfriend", "ydlonely",
  # Social
  "lhchild",
  # Treatment
  "rxdiab", "rxheart", "rxstrok", "rxarthr", "rxlung", "rxpsych", "trpsych",
  # Cancer/stroke
  "reccancr", "recstrok", "cancrst", "diagdiab",
  # Employment
  "dcwork", "jobsum", "workfast",
  # Weights
  "nwtresp", "scwtresp",
  # Inwave
  "pm"
)

# Harmonized waves 7-15
harm_long <- map_dfr(7:15, function(w) {
  extract_harm_vars(harm, w, harm_vars)
})

# Map harm_wave to RAND wave (they match: harm 7 = RAND 7, etc.)
harm_long <- harm_long %>%
  mutate(wave = harm_wave) %>%
  left_join(wave_years, by = "wave")

cat("  Harmonized long format:", nrow(harm_long), "rows,", ncol(harm_long), "cols\n")

# --- 3. Merge RAND + Harmonized ---------------------------------------------
cat("\n=== Merging RAND + Harmonized ===\n")

cohort <- rand_long %>%
  left_join(harm_long %>% select(-interview_year, -harm_wave),
            by = c("HHIDPN", "wave"), suffix = c("", ".harm"))

# Rename .harm columns to avoid conflicts
# The merge creates duplicate columns; we'll prefer Harmonized for grip/activity
# and RAND for everything else

cat("  Merged cohort:", nrow(cohort), "rows,", ncol(cohort), "cols\n")

# --- 4. Basic Sample Selection ----------------------------------------------
cat("\n=== Sample Selection ===\n")

# Keep only respondents who were interviewed (not proxy, not missing)
cohort <- cohort %>%
  filter(!is.na(HHIDPN))

# Age restriction: 50+ at baseline (HRS eligibility)
# Use agey_b (age at interview, beginning)
cohort <- cohort %>%
  mutate(age = as.numeric(agey_b)) %>%
  filter(!is.na(age) & age >= 50)

cat("  After age restriction (50+):", nrow(cohort), "rows\n")
cat("  Unique individuals:", n_distinct(cohort$HHIDPN), "\n")

# --- 5. Save intermediate ---------------------------------------------------
saveRDS(cohort, file.path(project_root, "00_shared_cohort", "cohort_merged_intermediate.rds"))
cat("\n=== Intermediate cohort saved ===\n")
cat("  Rows:", nrow(cohort), "\n")
cat("  Columns:", ncol(cohort), "\n")
cat("  Unique HHIDPN:", n_distinct(cohort$HHIDPN), "\n")
cat("  Waves present:", paste(sort(unique(cohort$wave)), collapse = ", "), "\n")
