# =============================================================================
# Method 11: Diagnostics
# =============================================================================
library(dplyr)

project_root <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"
d <- readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "01_data", "model_data_ready.rds"))

cat("=== Diagnostic Summary ===\n")

# 1. Missing data pattern
cat("\n--- Missing Data ---\n")
state_vars <- c("fi_core", "adl_count", "iadl_count", "exposure_cognition",
                "exposure_depression", "exposure_bmi", "chronic_disease_count",
                "exposure_physical_activity", "current_smoker", "current_drinker",
                "married", "female", "age_centered")

missing_pct <- sapply(state_vars, function(v) {
  if (v %in% names(d)) round(mean(is.na(d[[v]])) * 100, 1) else NA
})
print(missing_pct)

# 2. Feature correlation
cat("\n--- Feature Correlations with fi_next ---\n")
features <- c("fi_core", "adl_count", "iadl_count", "exposure_cognition",
              "exposure_depression", "exposure_bmi", "chronic_disease_count", "age_centered")
cors <- sapply(features, function(v) {
  if (v %in% names(d)) round(cor(d[[v]], d$fi_next, use = "complete.obs"), 3) else NA
})
print(sort(abs(cors), decreasing = TRUE))

# 3. Distribution of predictions
models <- readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "05_results", "ml_models.rds"))
test <- d %>% filter(split == "test")
features_clean <- c("fi_core", "adl_count", "iadl_count", "exposure_cognition",
                     "exposure_depression", "exposure_bmi", "chronic_disease_count",
                     "age_centered", "female", "married", "current_smoker")

test_clean <- test %>% filter(complete.cases(across(all_of(c(features_clean, "fi_next")))))

pred <- predict(models$lm, newdata = test_clean)

cat("\n--- Prediction Diagnostics ---\n")
cat("  Observed FI range:", round(range(test_clean$fi_next), 3), "\n")
cat("  Predicted FI range:", round(range(pred), 3), "\n")
cat("  Mean observed:", round(mean(test_clean$fi_next), 4), "\n")
cat("  Mean predicted:", round(mean(pred), 4), "\n")
cat("  Correlation (obs vs pred):", round(cor(test_clean$fi_next, pred), 4), "\n")

# 4. Calibration
cat("\n--- Calibration (deciles) ---\n")
test_clean$pred_decile <- ntile(pred, 10)
calibration <- test_clean %>%
  group_by(pred_decile) %>%
  summarise(
    mean_obs = mean(fi_next),
    mean_pred = mean(pred),
    n = n(),
    .groups = "drop"
  )
print(calibration)

# 5. Residual analysis
residuals <- test_clean$fi_next - pred
cat("\n--- Residual Summary ---\n")
cat("  Mean residual:", round(mean(residuals), 4), "\n")
cat("  SD residual:", round(sd(residuals), 4), "\n")
cat("  Min:", round(min(residuals), 4), "\n")
cat("  Max:", round(max(residuals), 4), "\n")
