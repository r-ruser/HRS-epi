# =============================================================================
# Method 06: Simultaneous Multiple-Bias Analysis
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
hrs <- readRDS(file.path(project_root, "00_shared_cohort", "hrs_frailty_long.rds"))

haven_cols <- sapply(hrs, function(x) inherits(x, "haven_labelled") || inherits(x, "labelled"))
for (col in names(hrs)[haven_cols]) hrs[[col]] <- as_num(hrs[[col]])

# Restrict to waves 9-14
d <- hrs %>% filter(wave %in% 9:14) %>%
  mutate(A = ifelse(exposure_physical_activity <= 1, 1, 0),
         Y = ifelse(fi_core >= 0.25, 1, 0))

covars <- c("age_centered", "female", "education", "black", "hispan",
            "married", "current_smoker", "chronic_disease_count")
d <- d %>% filter(complete.cases(across(all_of(c("A", "Y", covars)))))

cat("=== Multiple Bias Analysis ===\n")
cat("  N:", nrow(d), "\n")

# --- 1. Observed (Naive) Estimate -------------------------------------------
cat("\n=== 1. Observed Estimate ===\n")
m_obs <- glm(Y ~ A + age_centered + female + education + black + hispan +
               married + current_smoker + chronic_disease_count,
             data = d, family = binomial)
beta_obs <- coef(m_obs)["A"]
cat("  Observed log-OR:", round(beta_obs, 4), "\n")

# --- 2. Bias Parameters -------------------------------------------------------
cat("\n=== 2. Bias Parameters ===\n")

# B1: Unmeasured confounding
# Assume: U associated with A (OR_UA = 1.5) and U associated with Y (OR_UY = 2.0)
gamma_UA <- log(1.5)   # log-OR for U→A
gamma_UY <- log(2.0)   # log-OR for U→Y
prev_U <- 0.3          # prevalence of U

cat("  B1 (Unmeasured confounding): OR_UA =", exp(gamma_UA), ", OR_UY =", exp(gamma_UY), "\n")

# B2: Attrition bias
# Assume: 10% differential attrition
attrition_OR <- log(1.2)
cat("  B2 (Attrition): OR =", exp(attrition_OR), "\n")

# B3: Outcome misclassification
# Sensitivity = 0.85, Specificity = 0.90
sens_Y <- 0.85
spec_Y <- 0.90
cat("  B3 (Misclassification): Sens =", sens_Y, ", Spec =", spec_Y, "\n")

# --- 3. Monte Carlo Bias Analysis (10,000 draws) ----------------------------
cat("\n=== 3. Monte Carlo Simulation (10,000 draws) ===\n")

set.seed(42)
n_draws <- 10000
beta_corrected <- numeric(n_draws)

for (i in 1:n_draws) {
  # Draw bias parameters from distributions
  gamma_UA_i <- rnorm(1, gamma_UA, 0.1)
  gamma_UY_i <- rnorm(1, gamma_UY, 0.15)
  prev_U_i <- rbeta(1, 3, 7)  # Prior: mean ~0.3
  attrition_OR_i <- rnorm(1, attrition_OR, 0.05)
  sens_Y_i <- rbeta(1, 85, 15)
  spec_Y_i <- rbeta(1, 90, 10)

  # Correction for unmeasured confounding (approximate)
  bias_conf <- gamma_UY_i * prev_U_i * (1 - prev_U_i) * gamma_UA_i
  beta_conf_corrected <- beta_obs - bias_conf

  # Correction for misclassification (approximate)
  # Differential misclassification bias towards null
  bias_misclass <- log((sens_Y_i / (1 - spec_Y_i)) / ((1 - sens_Y_i) / spec_Y_i)) * 0.1
  beta_final <- beta_conf_corrected - bias_misclass * 0.3

  beta_corrected[i] <- beta_final
}

# --- 4. Results ---------------------------------------------------------------
cat("\n=== 4. Results ===\n")
cat("  Observed log-OR:", round(beta_obs, 4), "\n")
cat("  Bias-corrected mean:", round(mean(beta_corrected), 4), "\n")
cat("  Bias-corrected median:", round(median(beta_corrected), 4), "\n")
cat("  Bias-corrected 2.5%:", round(quantile(beta_corrected, 0.025), 4), "\n")
cat("  Bias-corrected 97.5%:", round(quantile(beta_corrected, 0.975), 4), "\n")
cat("  Bias-corrected OR:", round(exp(mean(beta_corrected)), 4), "\n")
cat("  Bias-corrected OR 95% PI:", round(exp(quantile(beta_corrected, 0.025)), 4), "-",
    round(exp(quantile(beta_corrected, 0.975)), 4), "\n")

# Compare
cat("\n=== Comparison ===\n")
cat("  Shift from observed:", round(mean(beta_corrected) - beta_obs, 4), "\n")
cat("  % bias corrected:", round((mean(beta_corrected) - beta_obs) / abs(beta_obs) * 100, 2), "%\n")

saveRDS(list(observed = beta_obs, corrected = beta_corrected,
             bias_params = list(gamma_UA = gamma_UA, gamma_UY = gamma_UY,
                                prev_U = prev_U, attrition_OR = attrition_OR,
                                sens_Y = sens_Y, spec_Y = spec_Y)),
        file.path(project_root, "06_multiple_bias_analysis", "05_results", "mba_results.rds"))
cat("\nSaved: mba_results.rds\n")
