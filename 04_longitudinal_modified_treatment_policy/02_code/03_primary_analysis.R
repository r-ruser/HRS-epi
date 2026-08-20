# =============================================================================
# Method 04: Longitudinal Modified Treatment Policy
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

cat("=== Longitudinal Modified Treatment Policy ===\n")

# Use waves 9-14
d <- hrs %>% filter(wave %in% 9:14) %>%
  select(HHIDPN, wave, fi_core, exposure_physical_activity,
         age_centered, female, chronic_disease_count, exposure_depression) %>%
  filter(complete.cases(.))

# Create person-level panel
persons <- d %>% group_by(HHIDPN) %>% filter(n() >= 3) %>%
  summarise(.groups = "drop") %>% pull(HHIDPN)
d <- d %>% filter(HHIDPN %in% persons)

cat("  N:", nrow(d), "person-waves\n")
cat("  Persons:", n_distinct(d$HHIDPN), "\n")

# Define treatment policies
cat("\n=== Treatment Policies ===\n")

# Natural course: observed
d_natural <- d

# Mild policy: shift lowest quartile of physical activity up by 1
q25 <- quantile(d$exposure_physical_activity, 0.25, na.rm = TRUE)
d_mild <- d %>% mutate(A_policy = ifelse(exposure_physical_activity <= q25,
                                          exposure_physical_activity + 1, exposure_physical_activity))

# Moderate policy: shift lowest half up by 1
q50 <- quantile(d$exposure_physical_activity, 0.50, na.rm = TRUE)
d_moderate <- d %>% mutate(A_policy = ifelse(exposure_physical_activity <= q50,
                                              exposure_physical_activity + 1, exposure_physical_activity))

# Strong policy: set all below median to median
d_strong <- d %>% mutate(A_policy = ifelse(exposure_physical_activity < q50,
                                            q50, exposure_physical_activity))

# --- G-computation approach ---
cat("\n=== G-computation ===\n")

# Step 1: Outcome model at final wave
d_final <- d %>% filter(wave == max(wave)) %>%
  group_by(HHIDPN) %>% filter(wave == max(wave)) %>% ungroup()

d_penultimate <- d %>% filter(wave == max(wave) - 2)

# Model: FI_t+1 given FI_t, A_t, L_t
m_outcome <- lm(fi_core ~ exposure_physical_activity + fi_core + age_centered +
                  female + chronic_disease_count + exposure_depression, data = d)

# Predict under each policy
# For each person at each wave, predict counterfactual FI
predict_under_policy <- function(data, policy_data, model) {
  preds <- numeric(nrow(policy_data))
  for (i in 1:nrow(policy_data)) {
    row_i <- policy_data[i, ]
    row_i$exposure_physical_activity <- row_i$A_policy
    preds[i] <- predict(model, newdata = row_i)
  }
  return(preds)
}

# Natural course
pred_natural <- predict(m_outcome, newdata = d_natural)

# Mild policy
d_mild$A_policy <- ifelse(d_mild$exposure_physical_activity <= q25,
                          d_mild$exposure_physical_activity + 1,
                          d_mild$exposure_physical_activity)
pred_mild <- predict(m_outcome, newdata = d_mild)

# Moderate policy
d_moderate$A_policy <- ifelse(d_moderate$exposure_physical_activity <= q50,
                              d_moderate$exposure_physical_activity + 1,
                              d_moderate$exposure_physical_activity)
pred_moderate <- predict(m_outcome, newdata = d_moderate)

# Strong policy
d_strong$A_policy <- ifelse(d_strong$exposure_physical_activity < q50,
                            q50, d_strong$exposure_physical_activity)
pred_strong <- predict(m_outcome, newdata = d_strong)

# Summary
cat("\n=== Policy Effects ===\n")
policy_results <- data.frame(
  Policy = c("Natural Course", "Mild", "Moderate", "Strong"),
  Mean_FI = c(round(mean(pred_natural), 4), round(mean(pred_mild), 4),
              round(mean(pred_moderate), 4), round(mean(pred_strong), 4)),
  Difference_from_natural = c(0,
                              round(mean(pred_mild) - mean(pred_natural), 4),
                              round(mean(pred_moderate) - mean(pred_natural), 4),
                              round(mean(pred_strong) - mean(pred_natural), 4)),
  Pct_change = c(0,
                 round((mean(pred_mild) - mean(pred_natural)) / mean(pred_natural) * 100, 2),
                 round((mean(pred_moderate) - mean(pred_natural)) / mean(pred_natural) * 100, 2),
                 round((mean(pred_strong) - mean(pred_natural)) / mean(pred_natural) * 100, 2))
)
print(policy_results)

cat("\n=== Interpretation ===\n")
cat("  Strongest feasible policy reduces predicted FI by",
    abs(policy_results$Difference_from_natural[4]), "\n")
cat("  This corresponds to a", abs(policy_results$Pct_change[4]), "% reduction\n")

saveRDS(list(policy_results = policy_results, model = m_outcome,
             predictions = list(natural = pred_natural, mild = pred_mild,
                                moderate = pred_moderate, strong = pred_strong)),
        file.path(project_root, "04_longitudinal_modified_treatment_policy", "05_results", "lmtp_results.rds"))
cat("\nSaved: lmtp_results.rds\n")
