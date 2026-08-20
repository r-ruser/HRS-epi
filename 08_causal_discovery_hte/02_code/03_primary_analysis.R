# =============================================================================
# Method 08: Causal Discovery + HTE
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

# Convert haven_labelled
for (col in names(hrs)) hrs[[col]] <- as_num(hrs[[col]])

cat("=== Causal Discovery Analysis ===\n")

# Use waves 7-14 for temporal structure
d <- hrs %>% filter(wave %in% 7:14) %>%
  select(HHIDPN, wave, fi_core, chronic_disease_count, exposure_depression,
         exposure_cognition, exposure_bmi, current_smoker, exposure_physical_activity) %>%
  filter(complete.cases(.))

cat("  N:", nrow(d), "\n")
cat("  Unique individuals:", n_distinct(d$HHIDPN), "\n")

# Create lagged variables (t → t+1)
d_lag <- d %>%
  group_by(HHIDPN) %>%
  arrange(wave) %>%
  mutate(
    fi_next = lead(fi_core, 1),
    chronic_next = lead(chronic_disease_count, 1),
    depr_next = lead(exposure_depression, 1),
    cog_next = lead(exposure_cognition, 1),
    bmi_next = lead(exposure_bmi, 1),
    wave_next = lead(wave, 1)
  ) %>%
  filter(!is.na(fi_next) & wave_next == wave + 2) %>%
  ungroup()

cat("  Lagged pairs:", nrow(d_lag), "\n")

# --- Expert DAG edges ---
cat("\n=== Expert DAG (pre-specified) ===\n")
expert_edges <- data.frame(
  from = c("chronic_disease_count", "exposure_depression", "exposure_bmi",
           "current_smoker", "exposure_cognition", "exposure_physical_activity"),
  to = c("fi_core", "fi_core", "fi_core", "fi_core", "fi_core", "fi_core"),
  evidence = c("established", "established", "probable", "established", "established", "established")
)
print(expert_edges)

# --- Conditional Independence Tests ---
cat("\n=== Conditional Independence Tests (temporal) ===\n")

variables <- c("fi_core", "chronic_disease_count", "exposure_depression",
               "exposure_cognition", "exposure_bmi", "current_smoker")

# Test: X_t → Y_{t+1} (each variable at t predicts fi_next)
test_results <- data.frame()
for (var in variables) {
  if (var %in% names(d_lag)) {
    formula_str <- paste("fi_next ~", var, "+ chronic_disease_count + exposure_depression + exposure_cognition + exposure_bmi")
    m_full <- tryCatch(lm(as.formula(formula_str), data = d_lag), error = function(e) NULL)
    m_reduced <- tryCatch(lm(fi_next ~ chronic_disease_count + exposure_depression + exposure_cognition + exposure_bmi, data = d_lag), error = function(e) NULL)

    if (!is.null(m_full) & !is.null(m_reduced)) {
      ftest <- anova(m_reduced, m_full)
      p_val <- ftest$`Pr(>F)`[2]
      coef_est <- coef(m_full)[var]

      test_results <- rbind(test_results, data.frame(
        variable = var,
        coef_t_to_fi_next = round(coef_est, 4),
        p_value = round(p_val, 4),
        significant = ifelse(p_val < 0.05, "YES", "no"),
        stringsAsFactors = FALSE
      ))
    }
  }
}
print(test_results)

# --- Bootstrap Edge Stability ---
cat("\n=== Bootstrap Edge Stability (100 resamples) ===\n")

set.seed(42)
n_boot <- 100
edge_stability <- matrix(0, length(variables), n_boot)

for (b in 1:n_boot) {
  boot_idx <- sample(1:nrow(d_lag), replace = TRUE)
  boot_data <- d_lag[boot_idx, ]

  for (i in seq_along(variables)) {
    var <- variables[i]
    if (var %in% names(boot_data)) {
      formula_str <- paste("fi_next ~", var, "+ chronic_disease_count + exposure_depression + exposure_cognition + exposure_bmi")
      m_boot <- tryCatch(lm(as.formula(formula_str), data = boot_data), error = function(e) NULL)
      if (!is.null(m_boot) && var %in% names(coef(m_boot))) {
        p_boot <- tryCatch(
          anova(lm(fi_next ~ chronic_disease_count + exposure_depression + exposure_cognition + exposure_bmi, data = boot_data), m_boot)$`Pr(>F)`[2],
          error = function(e) 1
        )
        edge_stability[i, b] <- ifelse(p_boot < 0.05, 1, 0)
      }
    }
  }
}

# Stability = proportion of bootstrap samples with significant edge
stability_scores <- rowMeans(edge_stability)
edge_summary <- data.frame(
  variable = variables,
  stability = round(stability_scores, 3),
  interpretation = ifelse(stability_scores > 0.8, "stable",
                          ifelse(stability_scores > 0.5, "moderate", "unstable"))
)
print(edge_summary)

# --- Discovered edges not in expert DAG ---
cat("\n=== Novel Candidate Edges ===\n")
novel_edges <- test_results %>%
  filter(significant == "YES") %>%
  filter(!variable %in% c("chronic_disease_count", "exposure_depression")) %>%
  mutate(confidence = "candidate")
print(novel_edges)

# Save results
results <- list(
  expert_edges = expert_edges,
  test_results = test_results,
  edge_stability = edge_summary,
  novel_edges = novel_edges
)

saveRDS(results, file.path(project_root, "08_causal_discovery_hte", "05_results", "discovery_results.rds"))
cat("\nSaved: discovery_results.rds\n")
