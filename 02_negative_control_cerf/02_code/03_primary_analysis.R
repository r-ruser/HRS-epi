# =============================================================================
# Method 02: Negative-control CERF — Primary Analysis
# =============================================================================
library(dplyr)
library(splines)

project_root <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"
d <- readRDS(file.path(project_root, "02_negative_control_cerf", "01_data", "cerf_cohort.rds"))

# Ensure all covariates are numeric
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

# Convert key variables to numeric
for (v in c("age_centered", "female", "education", "black", "hispan",
            "married", "current_smoker", "chronic_disease_count",
            "exposure_physical_activity", "fi_core", "census_region")) {
  if (v %in% names(d)) d[[v]] <- as_num(d[[v]])
}

# Covariates
covars <- c("age_centered", "female", "education", "black", "hispan",
            "married", "current_smoker", "chronic_disease_count")

d <- d %>% filter(complete.cases(across(all_of(c("exposure_physical_activity", "fi_core", covars)))))

cat("=== Analysis sample ===\n")
cat("  N:", nrow(d), "\n")

# --- 1. Linear Regression (crude and adjusted) --------------------------------
cat("\n=== 1. Linear Regression ===\n")

# Crude
m_crude <- lm(fi_core ~ exposure_physical_activity, data = d)
cat("  Crude beta:", round(coef(m_crude)[2], 4), "\n")

# Adjusted
m_adj <- lm(fi_core ~ exposure_physical_activity + age_centered + female +
              education + black + hispan + married + current_smoker +
              chronic_disease_count, data = d)
cat("  Adjusted beta:", round(coef(m_adj)[2], 4),
    " (95% CI:", round(confint(m_adj)[2, 1], 4), ",",
    round(confint(m_adj)[2, 2], 4), ")\n")

# --- 2. GAM for CERF ----------------------------------------------------------
cat("\n=== 2. GAM (CERF) ===\n")

# Use natural splines as GAM proxy
m_gam <- lm(fi_core ~ ns(exposure_physical_activity, df = 4) +
              age_centered + female + education + black + hispan +
              married + current_smoker + chronic_disease_count, data = d)

# Predict CERF at each exposure level
exposure_grid <- data.frame(
  exposure_physical_activity = seq(min(d$exposure_physical_activity, na.rm = TRUE),
                                   max(d$exposure_physical_activity, na.rm = TRUE),
                                   length.out = 50),
  age_centered = 0, female = 0.5, education = mean(d$education, na.rm = TRUE),
  black = 0, hispan = 0, married = 0.5, current_smoker = 0.1,
  chronic_disease_count = mean(d$chronic_disease_count, na.rm = TRUE)
)

cerf_pred <- predict(m_gam, newdata = exposure_grid, se.fit = TRUE)
exposure_grid$cerf <- cerf_pred$fit
exposure_grid$cerf_se <- cerf_pred$se.fit
exposure_grid$cerf_lower <- cerf_pred$fit - 1.96 * cerf_pred$se.fit
exposure_grid$cerf_upper <- cerf_pred$fit + 1.96 * cerf_pred$se.fit

cat("  CERF range:", round(range(exposure_grid$cerf), 4), "\n")

# --- 3. Negative Control ------------------------------------------------------
cat("\n=== 3. Negative Control ===\n")

# Census region should NOT affect frailty after adjusting for SES/behaviors
# If it does, suggests residual confounding
m_nc <- lm(fi_core ~ exposure_physical_activity + census_region +
             age_centered + female + education + black + hispan +
             married + current_smoker + chronic_disease_count, data = d)

# Test if census_region is associated with outcome (should not be strongly)
nc_test <- anova(m_adj, m_nc)
cat("  Negative control (census_region) F-test p-value:", round(nc_test$`Pr(>F)`[2], 4), "\n")
cat("  If p < 0.05, suggests residual confounding\n")

# --- 4. Bootstrap CERF --------------------------------------------------------
cat("\n=== 4. Bootstrap CERF ===\n")

set.seed(42)
n_boot <- 200
boot_cerf <- matrix(NA, n_boot, nrow(exposure_grid))

for (b in 1:n_boot) {
  boot_idx <- sample(1:nrow(d), replace = TRUE)
  boot_data <- d[boot_idx, ]
  m_boot <- tryCatch(
    lm(fi_core ~ ns(exposure_physical_activity, df = 4) +
         age_centered + female + education + black + hispan +
         married + current_smoker + chronic_disease_count, data = boot_data),
    error = function(e) NULL
  )
  if (!is.null(m_boot)) {
    boot_cerf[b, ] <- predict(m_boot, newdata = exposure_grid)
  }
}

# 95% CI from bootstrap
exposure_grid$boot_lower <- apply(boot_cerf, 2, quantile, 0.025, na.rm = TRUE)
exposure_grid$boot_upper <- apply(boot_cerf, 2, quantile, 0.975, na.rm = TRUE)

cat("  Bootstrap CI computed\n")

# Save results
results <- list(
  crude = m_crude,
  adjusted = m_adj,
  gam = m_gam,
  negative_control = m_nc,
  nc_test = nc_test,
  cerf_grid = exposure_grid,
  boot_cerf = boot_cerf
)

saveRDS(results, file.path(project_root, "02_negative_control_cerf", "05_results", "cerf_results.rds"))
cat("\nSaved: cerf_results.rds\n")
