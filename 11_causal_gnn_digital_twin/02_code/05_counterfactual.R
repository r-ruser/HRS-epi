# =============================================================================
# Method 11: Counterfactual Simulation
# =============================================================================
# CRUCIAL: Distinguishes FORECAST from COUNTERFACTUAL CAUSAL PREDICTION
# - Forecast: E[S_{t+1} | S_t, A_t] (observed treatment)
# - Counterfactual: E[S_{t+1} | do(A_t = a*)] (intervention)
# The counterfactual requires causal assumptions (unconfoundedness)
# =============================================================================

library(dplyr)

project_root <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"
d <- readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "01_data", "model_data_ready.rds"))

models <- readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "05_results", "ml_models.rds"))

# Select 100 individuals with complete data for demonstration
set.seed(123)
demo_persons <- d %>%
  filter(!is.na(exposure_physical_activity) & !is.na(fi_core)) %>%
  group_by(HHIDPN) %>%
  filter(n() >= 3) %>%
  ungroup() %>%
  distinct(HHIDPN) %>%
  slice_head(n = 100) %>%
  pull(HHIDPN)

d_demo <- d %>% filter(HHIDPN %in% demo_persons)

# --- Observed Trajectory (Forecast) -----------------------------------------
cat("=== Observed Trajectory (Forecast) ===\n")
d_demo$fi_forecast <- predict(models$lm, newdata = d_demo)

# --- Counterfactual: Set all to "physically active" -------------------------
cat("\n=== Counterfactual: Active Lifestyle Intervention ===\n")

# Create counterfactual dataset: set physical activity = 1 (active)
d_cf <- d_demo %>%
  mutate(
    # Intervention: set physical activity to 1 (active)
    exposure_physical_activity = 1,
    # Keep other variables unchanged
  )

d_cf$fi_counterfactual <- predict(models$lm, newdata = d_cf)

# --- Compare trajectories by person -----------------------------------------
cat("\n=== Individual Trajectory Comparison ===\n")

trajectory_comparison <- d_demo %>%
  select(HHIDPN, wave, fi_core, fi_forecast) %>%
  left_join(
    d_cf %>% select(HHIDPN, wave, fi_counterfactual),
    by = c("HHIDPN", "wave")
  ) %>%
  mutate(
    fi_diff = fi_counterfactual - fi_forecast,
    fi_diff_pct = fi_diff / fi_forecast * 100
  )

cat("  Mean forecasted FI:", round(mean(trajectory_comparison$fi_forecast, na.rm = TRUE), 4), "\n")
cat("  Mean counterfactual FI:", round(mean(trajectory_comparison$fi_counterfactual, na.rm = TRUE), 4), "\n")
cat("  Mean difference:", round(mean(trajectory_comparison$fi_diff, na.rm = TRUE), 4), "\n")
cat("  Mean % change:", round(mean(trajectory_comparison$fi_diff_pct, na.rm = TRUE), 2), "%\n")

# --- Counterfactual: Reduce depression by 50% -------------------------------
cat("\n=== Counterfactual: Depression Reduction ===\n")

d_cf_depr <- d_demo %>%
  mutate(exposure_depression = exposure_depression * 0.5)

d_cf_depr$fi_cf_depression <- predict(models$lm, newdata = d_cf_depr)

cat("  Mean forecasted FI:", round(mean(d_demo$fi_forecast, na.rm = TRUE), 4), "\n")
cat("  Mean counterfactual (depression↓50%):", round(mean(d_cf_depr$fi_cf_depression, na.rm = TRUE), 4), "\n")

# --- WARNING -----------------------------------------------------------------
cat("\n================================================================\n")
cat("CAUTION: These counterfactual predictions assume:\n")
cat("  1. Unconfoundedness (no unmeasured confounders)\n")
cat("  2. Correct outcome model specification\n")
cat("  3. Positivity (overlap in treatment distribution)\n")
cat("The 'digital twin' is a simulation tool, NOT a causal effect estimate.\n")
cat("真正的因果推断需要 g-computation, TMLE, or IPW.\n")
cat("================================================================\n")

saveRDS(trajectory_comparison, file.path(project_root, "11_causal_gnn_digital_twin", "05_results", "counterfactual_results.rds"))
cat("\nSaved: counterfactual_results.rds\n")
