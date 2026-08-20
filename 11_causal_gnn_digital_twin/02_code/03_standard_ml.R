# =============================================================================
# Method 11: Standard ML Models — Predict S_{t+1} from S_t
# =============================================================================
library(dplyr)

project_root <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"

d <- readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "01_data", "model_data_ready.rds"))

# Define features (state at time t)
features <- c("fi_core_z", "adl_count_z", "iadl_count_z", "cognition_z",
              "depression_z", "bmi_z", "disease_count_z", "age_z",
              "female", "married", "current_smoker")

# Remove rows with NA features
d_clean <- d %>%
  filter(complete.cases(across(all_of(c(features, "fi_next")))))

cat("=== Clean dataset ===\n")
cat("  N:", nrow(d_clean), "\n")
cat("  Train:", sum(d_clean$split == "train"), "\n")
cat("  Test:", sum(d_clean$split == "test"), "\n")

train <- d_clean %>% filter(split == "train")
test <- d_clean %>% filter(split == "test")

# --- Model 1: Linear Regression ---------------------------------------------
cat("\n=== Model 1: Linear Regression ===\n")
formula_str <- paste("fi_next ~", paste(features, collapse = " + "))
model_lm <- lm(as.formula(formula_str), data = train)

pred_lm_train <- predict(model_lm, newdata = train)
pred_lm_test <- predict(model_lm, newdata = test)

rmse_lm_train <- sqrt(mean((train$fi_next - pred_lm_train)^2, na.rm = TRUE))
rmse_lm_test <- sqrt(mean((test$fi_next - pred_lm_test)^2, na.rm = TRUE))
r2_lm_test <- 1 - sum((test$fi_next - pred_lm_test)^2) / sum((test$fi_next - mean(test$fi_next))^2)

cat("  RMSE (train):", round(rmse_lm_train, 4), "\n")
cat("  RMSE (test):", round(rmse_lm_test, 4), "\n")
cat("  R² (test):", round(r2_lm_test, 4), "\n")

# --- Model 2: Logistic Regression (for binary frailty) ----------------------
cat("\n=== Model 2: Logistic Regression (frailty incidence) ===\n")
d_clean_bin <- d_clean %>% filter(!is.na(frail_next))
train_bin <- d_clean_bin %>% filter(split == "train")
test_bin <- d_clean_bin %>% filter(split == "test")

formula_bin <- paste("frail_next ~", paste(features, collapse = " + "))
model_glm <- glm(as.formula(formula_bin), data = train_bin, family = binomial)

pred_glm_prob <- predict(model_glm, newdata = test_bin, type = "response")
pred_glm_class <- ifelse(pred_glm_prob >= 0.5, 1, 0)
accuracy_glm <- mean(pred_glm_class == test_bin$frail_next, na.rm = TRUE)
auc_glm <- tryCatch({
  pred_obj <- prediction(pred_glm_prob, test_bin$frail_next)
  performance(pred_obj, "auc")@y.values[[1]]
}, error = function(e) NA)

cat("  Accuracy:", round(accuracy_glm, 4), "\n")
cat("  AUC:", round(auc_glm, 4), "\n")

# --- Model 3: Random Forest (using ranger if available) ---------------------
cat("\n=== Model 3: Random Forest ===\n")
rf_available <- requireNamespace("ranger", quietly = TRUE)

if (rf_available) {
  library(ranger)
  model_rf <- ranger(as.formula(formula_str), data = train, num.trees = 500, importance = "impurity")
  pred_rf_test <- predict(model_rf, data = test)$predictions
  rmse_rf_test <- sqrt(mean((test$fi_next - pred_rf_test)^2, na.rm = TRUE))
  r2_rf_test <- 1 - sum((test$fi_next - pred_rf_test)^2) / sum((test$fi_next - mean(test$fi_next))^2)
  cat("  RMSE (test):", round(rmse_rf_test, 4), "\n")
  cat("  R² (test):", round(r2_rf_test, 4), "\n")

  # Variable importance
  imp <- model_rf$variable.importance
  cat("\n  Variable Importance:\n")
  print(sort(imp, decreasing = TRUE))
} else {
  cat("  ranger not available; using stepwise glm as proxy\n")
  model_rf <- step(lm(as.formula(formula_str), data = train), direction = "both", trace = 0)
  pred_rf_test <- predict(model_rf, newdata = test)
  rmse_rf_test <- sqrt(mean((test$fi_next - pred_rf_test)^2, na.rm = TRUE))
  r2_rf_test <- 1 - sum((test$fi_next - pred_rf_test)^2) / sum((test$fi_next - mean(test$fi_next))^2)
  cat("  RMSE (test):", round(rmse_rf_test, 4), "\n")
  cat("  R² (test):", round(r2_rf_test, 4), "\n")
}

# --- Summary Table -----------------------------------------------------------
cat("\n=== Model Comparison ===\n")
results <- data.frame(
  Model = c("Linear Regression", "Logistic (AUC)", "Random Forest"),
  RMSE_test = c(rmse_lm_test, NA, rmse_rf_test),
  R2_test = c(r2_lm_test, NA, r2_rf_test),
  Accuracy = c(NA, accuracy_glm, NA),
  AUC = c(NA, auc_glm, NA)
)
print(results)

saveRDS(list(lm = model_lm, glm = model_glm, rf = model_rf,
             results = results,
             pred_lm = pred_lm_test, pred_rf = pred_rf_test),
        file.path(project_root, "11_causal_gnn_digital_twin", "05_results", "ml_models.rds"))
cat("\n  Saved: ml_models.rds\n")
