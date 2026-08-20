# =============================================================================
# Method 09: Constructed IV + Measurement Error
# =============================================================================
library(dplyr)

as_num <- function(x) {
  if (is.null(x)) return(rep(NA_real_, 1))
  if (inherits(x, "haven_labelled") || inherits(x, "labelled") || is.factor(x) || is.character(x)) {
    attrs <- tryCatch(attributes(x), error = function(e) NULL)
    x <- unclass(x)
    if (!is.null(attrs[["labels"]])) attr(x, "labels") <- NULL
    if (!is.null(attrs[["class"]])) attr(x, "class") <- NULL
    return(suppressWarnings(as.numeric(x)))
  } else { return(as.numeric(x)) }
}

project_root <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"
hrs <- readRDS(file.path(project_root, "00_shared_cohort", "hrs_frailty_long.rds"))

for (col in names(hrs)) hrs[[col]] <- as_num(hrs[[col]])

cat("=== Measurement Error Analysis ===\n")

# Use waves 7-14 where both self-report and physical measures available
d <- hrs %>% filter(wave %in% 7:14) %>%
  filter(!is.na(exposure_bmi) & !is.na(fi_core))

cat("  N:", nrow(d), "\n")

# --- Scenario 1: BMI (self-reported vs measured) ---
cat("\n=== Scenario 1: BMI Measurement Error ===\n")

# Self-reported BMI (exposure_bmi) vs Measured BMI (exposure_measured_bmi)
bmi_data <- d %>% filter(!is.na(exposure_measured_bmi))
cat("  N with both measures:", nrow(bmi_data), "\n")

if (nrow(bmi_data) > 100) {
  # Reliability ratio
  var_sr <- var(bmi_data$exposure_bmi, na.rm = TRUE)
  var_obj <- var(bmi_data$exposure_measured_bmi, na.rm = TRUE)
  reliability <- var_obj / var_sr
  cat("  Variance (self-report):", round(var_sr, 3), "\n")
  cat("  Variance (measured):", round(var_obj, 3), "\n")
  cat("  Reliability ratio:", round(reliability, 3), "\n")

  # Naive regression (uses self-report)
  m_naive <- lm(fi_core ~ exposure_bmi + age_centered + female + chronic_disease_count, data = bmi_data)
  beta_naive <- coef(m_naive)["exposure_bmi"]

  # Regression calibration (use measured as reference)
  # Corrected beta = beta_naive / reliability
  beta_calibrated <- beta_naive / reliability

  cat("\n  Naive beta (self-report):", round(beta_naive, 4), "\n")
  cat("  Calibrated beta:", round(beta_calibrated, 4), "\n")
  cat("  Bias from measurement error:", round(abs(beta_naive - beta_calibrated), 4), "\n")

  # SIMEX approximation
  cat("\n  SIMEX approximation:\n")
  lambda_values <- c(0.5, 1.0, 1.5, 2.0)
  simex_results <- data.frame()

  for (lam in lambda_values) {
    # Add measurement error proportional to lambda
    bmi_data$exposure_bmi_simex <- bmi_data$exposure_bmi +
      rnorm(nrow(bmi_data), 0, sqrt(lam * var(bmi_data$exposure_bmi - bmi_data$exposure_measured_bmi, na.rm = TRUE)))

    m_simex <- lm(fi_core ~ exposure_bmi_simex + age_centered + female + chronic_disease_count, data = bmi_data)
    simex_results <- rbind(simex_results, data.frame(
      lambda = lam,
      beta = round(coef(m_simex)["exposure_bmi_simex"], 4)
    ))
  }

  # Extrapolate to lambda = -1 (true value)
  simex_fit <- lm(beta ~ lambda, data = simex_results)
  beta_simex <- predict(simex_fit, newdata = data.frame(lambda = -1))

  cat("  SIMEX-corrected beta:", round(beta_simex, 4), "\n")
}

# --- Scenario 2: Chronic disease (self-report only) ---
cat("\n=== Scenario 2: Chronic Disease Self-report Error ===\n")

# Use chronic_disease_count (self-report) as exposure
# No objective measure available → state SIMULATION_REQUIRED
cat("  NO objective measure of chronic disease count available locally\n")
cat("  Status: SIMULATION_REQUIRED\n")

# Simulation: assume 20% misclassification
set.seed(42)
n_sim <- 1000
sim_betas <- numeric(n_sim)

for (i in 1:n_sim) {
  # Simulate misclassified chronic disease
  d_sim <- d %>%
    mutate(
      disease_true = chronic_disease_count,
      disease_error = disease_true + rbinom(n(), 1, 0.2) * sample(c(-1, 1), n(), replace = TRUE),
      disease_error = pmax(0, disease_error)
    )

  m_sim <- lm(fi_core ~ disease_error + age_centered + female + exposure_bmi, data = d_sim)
  sim_betas[i] <- coef(m_sim)["disease_error"]
}

cat("  Simulated naive beta (20% error):", round(mean(sim_betas), 4), "\n")
cat("  True beta (no error):", round(coef(lm(fi_core ~ chronic_disease_count + age_centered + female + exposure_bmi, data = d))["chronic_disease_count"], 4), "\n")
cat("  Attenuation bias:", round(abs(mean(sim_betas) - coef(lm(fi_core ~ chronic_disease_count + age_centered + female + exposure_bmi, data = d))["chronic_disease_count"]), 4), "\n")

# --- Summary ---
cat("\n=== Measurement Error Summary ===\n")
cat("  BMI: Reliability =", round(reliability, 3), "\n")
cat("  BMI: Naive bias =", round(abs(beta_naive - beta_calibrated), 4), "\n")
cat("  Chronic disease: 20% misclassification causes attenuation\n")

results <- list(
  bmi_reliability = reliability,
  bmi_naive = beta_naive,
  bmi_calibrated = beta_calibrated,
  bmi_simex = beta_simex,
  sim_betas = sim_betas
)

saveRDS(results, file.path(project_root, "09_constructed_iv_measurement_error", "05_results", "me_error_results.rds"))
cat("\nSaved: me_error_results.rds\n")
