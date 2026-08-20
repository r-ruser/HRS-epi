# =============================================================================
# Method 02: CERF Figures
# =============================================================================
library(dplyr)

project_root <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"
fig_dir <- file.path(project_root, "02_negative_control_cerf", "04_figures")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

results <- readRDS(file.path(project_root, "02_negative_control_cerf", "05_results", "cerf_results.rds"))
grid <- results$cerf_grid

# --- Figure 1: CERF Plot with Bootstrap CI -----------------------------------
pdf(file.path(fig_dir, "fig1_cerf.pdf"), width = 8, height = 6)

plot(grid$exposure_physical_activity, grid$cerf,
     type = "l", lwd = 2, col = "steelblue",
     xlab = "Physical Activity Level",
     ylab = "Expected Frailty Index",
     main = "Causal Exposure-Response Function (CERF)\nPhysical Activity → Frailty Index",
     ylim = range(c(grid$cerf_lower, grid$cerf_upper), na.rm = TRUE))

# Bootstrap CI
polygon(c(grid$exposure_physical_activity, rev(grid$exposure_physical_activity)),
        c(grid$boot_lower, rev(grid$boot_upper)),
        col = rgb(0.3, 0.5, 0.8, 0.2), border = NA)

# Gam CI
lines(grid$exposure_physical_activity, grid$cerf_lower, col = "gray50", lty = 2)
lines(grid$exposure_physical_activity, grid$cerf_upper, col = "gray50", lty = 2)

legend("topright",
       legend = c("CERF (GAM)", "95% Bootstrap CI", "95% Asymptotic CI"),
       col = c("steelblue", rgb(0.3, 0.5, 0.8, 0.4), "gray50"),
       lty = c(1, NA, 2), lwd = c(2, NA, 1), pch = c(NA, 15, NA))

dev.off()
cat("Saved: fig1_cerf.pdf\n")

# --- Figure 2: Negative Control Result ---------------------------------------
pdf(file.path(fig_dir, "fig2_negative_control.pdf"), width = 6, height = 5)

# Compare adjusted vs adjusted + negative control
coef_main <- coef(results$adjusted)["exposure_physical_activity"]
coef_nc <- coef(results$negative_control)["exposure_physical_activity"]

barplot(c(coef_main, coef_nc),
        names.arg = c("Main Model", "+ Negative Control\n(Census Region)"),
        main = "Negative Control Analysis",
        ylab = "Coefficient for Physical Activity",
        col = c("steelblue", "coral"),
        ylim = range(c(coef_main, coef_nc)) * 1.5)
abline(h = 0, lty = 2)

dev.off()
cat("Saved: fig2_negative_control.pdf\n")
