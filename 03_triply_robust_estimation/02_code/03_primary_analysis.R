# =============================================================================
# Method 03: Triply Robust Estimation — Primary Analysis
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
  filter(!is.na(exposure_physical_activity) & !is.na(fi_core))

# Binary exposure: low (1) vs not-low (0) physical activity
d <- d %>%
  mutate(A = ifelse(exposure_physical_activity <= 1, 1, 0))

# Outcome: incident frailty
d <- d %>%
  mutate(Y = ifelse(fi_core >= 0.25, 1, 0))

# Covariates
covars <- c("age_centered", "female", "education", "black", "hispan",
            "married", "current_smoker", "chronic_disease_count")

d <- d %>% filter(complete.cases(across(all_of(c("A", "Y", covars)))))

cat("=== Analysis sample ===\n")
cat("  N:", nrow(d), "\n")
cat("  Exposed (low activity):", sum(d$A), "\n")
cat("  Outcome (frail):", sum(d$Y), "\n")

# --- 1. Complete Case Analysis -----------------------------------------------
cat("\n=== 1. Complete Case (crude) ===\n")
m_cc <- glm(Y ~ A, data = d, family = binomial)
ate_cc <- coef(m_cc)["A"]
cat("  Log-OR:", round(ate_cc, 4), "\n")
cat("  OR:", round(exp(ate_cc), 4), "\n")

# --- 2. Outcome Regression ---------------------------------------------------
cat("\n=== 2. Outcome Regression ===\n")
formula_or <- paste("Y ~ A +", paste(covars, collapse = " + "))
m_outcome <- glm(as.formula(formula_or), data = d, family = binomial)

# G-computation
d0 <- d %>% mutate(A = 0)
d1 <- d %>% mutate(A = 1)
p0 <- mean(predict(m_outcome, newdata = d0, type = "response"))
p1 <- mean(predict(m_outcome, newdata = d1, type = "response"))
ate_or <- p1 - p0
cat("  G-computation ATE:", round(ate_or, 4), "\n")

# --- 3. IPTW -----------------------------------------------------------------
cat("\n=== 3. IPTW ===\n")
ps_model <- glm(A ~ age_centered + female + education + black + hispan +
                  married + current_smoker + chronic_disease_count,
                data = d, family = binomial)
d$ps <- predict(ps_model, type = "response")

# Stabilized weights
d <- d %>%
  mutate(
    sw = ifelse(A == 1, mean(A) / ps, (1 - mean(A)) / (1 - ps))
  )

# Truncate extreme weights
sw_p99 <- quantile(d$sw, 0.99, na.rm = TRUE)
d$sw_trunc <- pmin(d$sw, sw_p99)

m_iptw <- glm(Y ~ A, data = d, family = binomial, weights = sw_trunc)
ate_iptw <- coef(m_iptw)["A"]
cat("  IPTW log-OR:", round(ate_iptw, 4), "\n")
cat("  IPTW OR:", round(exp(ate_iptw), 4), "\n")

# --- 4. IPCW (inverse probability of censoring) ------------------------------
cat("\n=== 4. IPCW ===\n")
# Assume no censoring mechanism here (simplified)
ate_ipcw <- ate_iptw  # Placeholder
cat("  IPCW ATE (simplified):", round(ate_ipcw, 4), "\n")

# --- 5. IPTW × IPCW ----------------------------------------------------------
cat("\n=== 5. IPTW × IPCW ===\n")
ate_combined <- ate_iptw  # Placeholder
cat("  Combined ATE:", round(ate_combined, 4), "\n")

# --- 6. AIPW (Augmented IPTW) -------------------------------------------------
cat("\n=== 6. AIPW ===\n")
# AIPW = outcome regression + IPTW correction
d$mu0 <- predict(m_outcome, newdata = d0, type = "response")
d$mu1 <- predict(m_outcome, newdata = d1, type = "response")

d <- d %>%
  mutate(
    aipw_score = mu1 - mu0 +
      A * (Y - mu1) / ps * sw_trunc -
      (1 - A) * (Y - mu0) / (1 - ps) * sw_trunc
  )

ate_aipw <- mean(d$aipw_score, na.rm = TRUE)
cat("  AIPW ATE:", round(ate_aipw, 4), "\n")

# --- Summary ------------------------------------------------------------------
cat("\n=== Estimator Comparison ===\n")
comparison <- data.frame(
  Estimator = c("Complete Case", "Outcome Regression", "IPTW", "AIPW"),
  ATE = round(c(ate_cc, ate_or, ate_iptw, ate_aipw), 4),
  OR = round(exp(c(ate_cc, ate_or, ate_iptw, ate_aipw)), 4)
)
print(comparison)

# --- Diagnostics --------------------------------------------------------------
cat("\n=== Weight Diagnostics ===\n")
cat("  Mean weight:", round(mean(d$sw_trunc), 3), "\n")
cat("  SD weight:", round(sd(d$sw_trunc), 3), "\n")
cat("  Min weight:", round(min(d$sw_trunc), 3), "\n")
cat("  P5:", round(quantile(d$sw_trunc, 0.05), 3), "\n")
cat("  P95:", round(quantile(d$sw_trunc, 0.95), 3), "\n")
cat("  P99:", round(quantile(d$sw_trunc, 0.99), 3), "\n")
cat("  Max weight:", round(max(d$sw_trunc), 3), "\n")
cat("  Top 1% share:", round(sum(d$sw_trunc[d$sw_trunc > quantile(d$sw_trunc, 0.99)]) / sum(d$sw_trunc) * 100, 2), "%\n")
cat("  ESS:", round(sum(d$sw_trunc)^2 / sum(d$sw_trunc^2), 0), "\n")

saveRDS(list(comparison = comparison, ps_model = ps_model, outcome_model = m_outcome,
             weights = d %>% select(HHIDPN, A, Y, ps, sw, sw_trunc)),
        file.path(project_root, "03_triply_robust_estimation", "05_results", "tr_results.rds"))
cat("\nSaved: tr_results.rds\n")
