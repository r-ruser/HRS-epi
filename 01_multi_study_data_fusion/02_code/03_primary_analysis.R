# =============================================================================
# Method 01: Multi-study Data Fusion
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

cat("=== Multi-study Data Fusion ===\n")

# Restrict to waves 7-14
d <- hrs %>% filter(wave %in% 7:14) %>%
  filter(!is.na(exposure_depression) & !is.na(fi_core))

# Dataset A: full cohort (questionnaire data)
d_A <- d
cat("  Dataset A (full):", nrow(d_A), "\n")

# Dataset B: physical measures subsample (with grip strength)
d_B <- d %>% filter(!is.na(exposure_bmi) & !is.na(fi_core))
cat("  Dataset B (measurement):", nrow(d_B), "\n")

# --- Selection into B ---
cat("\n=== Selection Model ===\n")
d$in_B <- ifelse(d$HHIDPN %in% d_B$HHIDPN, 1, 0)

m_select <- glm(in_B ~ age_centered + female + education + black + hispan +
                  married + current_smoker + chronic_disease_count + exposure_depression,
                data = d, family = binomial)

sel_pred <- predict(m_select, type = "response") > 0.5
cat("  Selection model accuracy:", round(mean(sel_pred == d$in_B), 3), "\n")

# --- 6 Estimators ---
cat("\n=== Estimator Comparison ===\n")

covars <- c("age_centered", "female", "education", "black", "hispan",
            "married", "current_smoker", "chronic_disease_count")

# (a) Full cohort A only
formula_a <- paste("fi_core ~ exposure_depression +", paste(covars, collapse = " + "))
m_a <- lm(as.formula(formula_a), data = d_A)
est_a <- coef(m_a)["exposure_depression"]

# (b) Measurement subsample B only
m_b <- lm(as.formula(formula_a), data = d_B)
est_b <- coef(m_b)["exposure_depression"]

# (c) Naive complete-data merge
m_c <- lm(as.formula(formula_a), data = d)
est_c <- coef(m_c)["exposure_depression"]

# (d) Standardization (g-computation on A, predict to A)
d_A0 <- d_A %>% mutate(exposure_depression = 0)
d_A1 <- d_A %>% mutate(exposure_depression = 1)
p0_a <- mean(predict(m_a, newdata = d_A0))
p1_a <- mean(predict(m_a, newdata = d_A1))
est_d <- p1_a - p0_a

# (e) Weighting-based fusion (IPW for selection into B)
ps_full <- predict(m_select, type = "response", newdata = d)
d$sw_fusion <- ifelse(d$in_B == 1, 1 / ps_full, 1 / (1 - ps_full))
sw_p99 <- quantile(d$sw_fusion, 0.99, na.rm = TRUE)
d$sw_fusion_trunc <- pmin(d$sw_fusion, sw_p99)

m_e <- lm(as.formula(formula_a), data = d, weights = sw_fusion_trunc)
est_e <- coef(m_e)["exposure_depression"]

# (f) AIPW estimator
d$mu0 <- predict(m_a, newdata = d_A0)[match(d$HHIDPN, d_A$HHIDPN)]
d$mu1 <- predict(m_a, newdata = d_A1)[match(d$HHIDPN, d_A$HHIDPN)]

aipw_scores <- d$mu1 - d$mu0 +
  d$in_B * (d$fi_core - d$mu1) / ps_full * d$sw_fusion_trunc -
  (1 - d$in_B) * (d$fi_core - d$mu0) / (1 - ps_full) * d$sw_fusion_trunc
est_f <- mean(aipw_scores, na.rm = TRUE)

# Summary
cat("\n=== Results ===\n")
comparison <- data.frame(
  Estimator = c("(a) Full cohort A", "(b) Subsample B", "(c) Naive merge",
                "(d) Standardization", "(e) Weighting fusion", "(f) AIPW"),
  Estimate = round(c(est_a, est_b, est_c, est_d, est_e, est_f), 4),
  N = c(nrow(d_A), nrow(d_B), nrow(d), nrow(d_A), nrow(d), nrow(d))
)
print(comparison)

# Balance
cat("\n=== Balance (SMD) ===\n")
smd <- sapply(covars, function(v) {
  m1 <- mean(d_B[[v]], na.rm = TRUE)
  m0 <- mean(d_A[[v]][!d_A$HHIDPN %in% d_B$HHIDPN], na.rm = TRUE)
  s1 <- sd(d_B[[v]], na.rm = TRUE)
  abs(m1 - m0) / s1
})
print(round(smd, 3))

saveRDS(list(comparison = comparison, selection_model = m_select, smd = smd),
        file.path(project_root, "01_multi_study_data_fusion", "05_results", "fusion_results.rds"))
cat("\nSaved: fusion_results.rds\n")
