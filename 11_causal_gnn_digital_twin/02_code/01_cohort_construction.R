# =============================================================================
# Method 11: Causal GNN / Digital Twin — Cohort Construction
# =============================================================================
library(dplyr)
library(tidyr)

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
raw_root <- "E:/公共数据库/7国老年数据库/HRS_USA"

cat("=== Loading data ===\n")
hrs <- readRDS(file.path(project_root, "00_shared_cohort", "hrs_frailty_long.rds"))

# Convert haven_labelled
haven_cols <- sapply(hrs, function(x) inherits(x, "haven_labelled") || inherits(x, "labelled"))
for (col in names(hrs)[haven_cols]) hrs[[col]] <- as_num(hrs[[col]])

# Restrict to waves 9-14 (physical activity + grip available)
cat("=== Restricting to waves 9-14 ===\n")
model_data <- hrs %>%
  filter(wave %in% 9:14) %>%
  arrange(HHIDPN, wave)

cat("  Person-waves:", nrow(model_data), "\n")
cat("  Unique individuals:", n_distinct(model_data$HHIDPN), "\n")

# Create person-level longitudinal sequences
person_sequences <- model_data %>%
  group_by(HHIDPN) %>%
  summarise(
    n_waves = n(),
    first_wave = min(wave),
    last_wave = max(wave),
    .groups = "drop"
  ) %>%
  filter(n_waves >= 2)  # Need at least 2 waves for trajectory

cat("  Individuals with ≥2 waves:", nrow(person_sequences), "\n")

model_data <- model_data %>%
  filter(HHIDPN %in% person_sequences$HHIDPN)

# Create lagged variables for sequence modeling
model_data <- model_data %>%
  group_by(HHIDPN) %>%
  arrange(wave) %>%
  mutate(
    fi_next = lead(fi_core, 1),
    adl_next = lead(adl_count, 1),
    cognition_next = lead(exposure_cognition, 1),
    depression_next = lead(exposure_depression, 1),
    wave_next = lead(wave, 1)
  ) %>%
  filter(!is.na(fi_next)) %>%
  ungroup()

cat("  Final person-wave pairs:", nrow(model_data), "\n")

saveRDS(model_data, file.path(project_root, "11_causal_gnn_digital_twin", "01_data", "model_data.rds"))
cat("  Saved: model_data.rds\n")
