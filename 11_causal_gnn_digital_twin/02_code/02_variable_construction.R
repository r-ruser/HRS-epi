# =============================================================================
# Method 11: Variable Construction — State Vector
# =============================================================================
library(dplyr)

as_num <- function(x) {
  if (is.null(x)) return(rep(NA_real_, 1))
  if (inherits(x, "haven_labelled") || inherits(x, "labelled")) {
    attrs <- attributes(x); x <- unclass(x)
    if (!is.null(attrs[["labels"]])) attr(x, "labels") <- NULL
    if (!is.null(attrs[["class"]])) attr(x, "class") <- NULL
    return(as.numeric(x))
  } else if (is.factor(x) || is.character(x)) {
    return(suppressWarnings(as.numeric(as.character(x))))
  } else { return(suppressWarnings(as.numeric(x))) }
}

project_root <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"

cat("=== Loading model data ===\n")
d <- readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "01_data", "model_data.rds"))

# Define state vector S_t
cat("=== Defining state vector ===\n")

state_vars <- c(
  "fi_core",           # Frailty index
  "adl_count",         # ADL limitations
  "iadl_count",        # IADL limitations
  "exposure_cognition", # Cognition score
  "exposure_depression", # Depression (CES-D)
  "exposure_bmi",      # BMI
  "chronic_disease_count", # Chronic diseases
  "exposure_physical_activity", # Physical activity
  "current_smoker",    # Smoking
  "current_drinker",   # Drinking
  "married",           # Marital status
  "female",            # Sex
  "age_centered"       # Age (centered at 65)
)

# Check which state variables exist and have data
state_availability <- sapply(state_vars, function(v) {
  if (v %in% names(d)) {
    pct <- mean(!is.na(d[[v]])) * 100
    return(paste0(round(pct, 1), "%"))
  } else { return("NOT_FOUND") }
})
print(state_availability)

# Standardize continuous state variables for neural network input
d <- d %>%
  mutate(
    fi_core_z = as.numeric(scale(fi_core)),
    adl_count_z = as.numeric(scale(adl_count)),
    iadl_count_z = as.numeric(scale(iadl_count)),
    cognition_z = as.numeric(scale(exposure_cognition)),
    depression_z = as.numeric(scale(exposure_depression)),
    bmi_z = as.numeric(scale(exposure_bmi)),
    disease_count_z = as.numeric(scale(chronic_disease_count)),
    age_z = as.numeric(scale(age_centered))
  )

# Create binary outcome for next-wave frailty
d <- d %>%
  mutate(
    frail_next = ifelse(fi_next >= 0.25, 1, 0),
    fried_frail_next = ifelse(fried_next == "frail", 1,
                              ifelse(fried_next %in% c("robust", "prefrail"), 0, NA))
  )

# Train/test split BY PERSON (80/20)
set.seed(42)
persons <- unique(d$HHIDPN)
train_persons <- sample(persons, size = floor(0.8 * length(persons)))
d$split <- ifelse(d$HHIDPN %in% train_persons, "train", "test")

cat("\n=== Split sizes ===\n")
cat("  Train:", sum(d$split == "train"), "person-waves\n")
cat("  Test:", sum(d$split == "test"), "person-waves\n")

# Temporal validation: train on waves 9-12, test on waves 13-14
d$temporal_split <- ifelse(d$wave <= 12, "train", "test")

cat("  Temporal train:", sum(d$temporal_split == "train"), "\n")
cat("  Temporal test:", sum(d$temporal_split == "test"), "\n")

saveRDS(d, file.path(project_root, "11_causal_gnn_digital_twin", "01_data", "model_data_ready.rds"))
cat("\n  Saved: model_data_ready.rds\n")
