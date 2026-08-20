# =============================================================================
# Method 11: Figures
# =============================================================================
library(dplyr)

project_root <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"
fig_dir <- file.path(project_root, "11_causal_gnn_digital_twin", "04_figures")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

d <- readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "01_data", "model_data_ready.rds"))
models <- readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "05_results", "ml_models.rds"))

features_clean <- c("fi_core", "adl_count", "iadl_count", "exposure_cognition",
                     "exposure_depression", "exposure_bmi", "chronic_disease_count",
                     "age_centered", "female", "married", "current_smoker")

# --- Figure 1: Observed vs Predicted ----------------------------------------
pdf(file.path(fig_dir, "fig1_observed_vs_predicted.pdf"), width = 8, height = 6)
test <- d %>% filter(split == "test") %>%
  filter(complete.cases(across(all_of(c(features_clean, "fi_next")))))

pred <- predict(models$lm, newdata = test)

plot(test$fi_next, pred,
     xlab = "Observed FI (t+1)", ylab = "Predicted FI (t+1)",
     main = "Observed vs Predicted Frailty Index",
     pch = 16, col = rgb(0, 0, 0, 0.3), cex = 0.8)
abline(0, 1, col = "red", lwd = 2)
legend("topleft",
       legend = c(paste("R² =", round(1 - sum((test$fi_next - pred)^2) / sum((test$fi_next - mean(test$fi_next))^2), 3)),
                  paste("RMSE =", round(sqrt(mean((test$fi_next - pred)^2)), 3))),
       bty = "n")
dev.off()
cat("Saved: fig1_observed_vs_predicted.pdf\n")

# --- Figure 2: Individual Trajectories (counterfactual) ---------------------
cf_results <- tryCatch(
  readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "05_results", "counterfactual_results.rds")),
  error = function(e) NULL
)

if (!is.null(cf_results)) {
  # Select 10 individuals with largest counterfactual effect
  top_persons <- cf_results %>%
    group_by(HHIDPN) %>%
    summarise(mean_diff = mean(fi_diff, na.rm = TRUE), .groups = "drop") %>%
    arrange(desc(abs(mean_diff))) %>%
    slice_head(n = 10) %>%
    pull(HHIDPN)

  pdf(file.path(fig_dir, "fig2_counterfactual_trajectories.pdf"), width = 12, height = 8)
  par(mfrow = c(2, 5))
  for (p in top_persons) {
    pdata <- cf_results %>% filter(HHIDPN == p)
    if (nrow(pdata) > 0) {
      plot(pdata$wave, pdata$fi_forecast, type = "l", col = "blue", lwd = 2,
           xlab = "Wave", ylab = "FI", main = paste("Person", p),
           ylim = range(c(pdata$fi_forecast, pdata$fi_counterfactual), na.rm = TRUE))
      lines(pdata$wave, pdata$fi_counterfactual, col = "red", lwd = 2, lty = 2)
      points(pdata$wave, pdata$fi_core, pch = 16, cex = 0.8)
      legend("topright", legend = c("Observed", "Forecast", "Counterfactual"),
             col = c("black", "blue", "red"), lty = c(NA, 1, 2), pch = c(16, NA, NA), cex = 0.6)
    }
  }
  dev.off()
  cat("Saved: fig2_counterfactual_trajectories.pdf\n")
}

# --- Figure 3: Model Comparison Barplot --------------------------------------
pdf(file.path(fig_dir, "fig3_model_comparison.pdf"), width = 8, height = 5)
results <- models$results
barplot(t(as.matrix(results[, c("RMSE_test", "R2_test")])),
        beside = TRUE, col = c("steelblue", "coral"),
        names.arg = results$Model,
        main = "Model Performance Comparison",
        ylab = "Value", las = 2)
legend("topright", legend = c("RMSE (test)", "R² (test)"), fill = c("steelblue", "coral"))
dev.off()
cat("Saved: fig3_model_comparison.pdf\n")
