# =============================================================================
# Method 07: CATE / HTE / Causal ML — Primary Analysis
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

d <- hrs %>% filter(wave %in% 9:14) %>%
  mutate(A = ifelse(exposure_physical_activity <= 1, 1, 0),
         Y = fi_core)

covars <- c("age_centered", "female", "education", "black", "hispan",
            "married", "current_smoker", "chronic_disease_count")
d <- d %>% filter(complete.cases(across(all_of(c("A", "Y", covars)))))

cat("=== HTE Analysis ===\n")
cat("  N:", nrow(d), "\n")

# --- 1. ATE (Average Treatment Effect) ---------------------------------------
cat("\n=== 1. ATE ===\n")
m_ate <- lm(Y ~ A + age_centered + female + education + black + hispan +
              married + current_smoker + chronic_disease_count, data = d)
ate <- coef(m_ate)["A"]
ci <- confint(m_ate)["A", ]
cat("  ATE:", round(ate, 4), " (95% CI:", round(ci[1], 4), ",", round(ci[2], 4), ")\n")

# --- 2. Interaction Regression -----------------------------------------------
cat("\n=== 2. Interaction Regression ===\n")
modifiers <- c("age_centered", "female", "chronic_disease_count")

hte_results <- data.frame()
for (mod in modifiers) {
  formula_int <- paste("Y ~ A *", mod, "+", paste(setdiff(covars, mod), collapse = " + "))
  m_int <- lm(as.formula(formula_int), data = d)
  int_coef <- paste0("A:", mod)
  if (int_coef %in% names(coef(m_int))) {
    beta_int <- coef(m_int)[int_coef]
    ci_int <- confint(m_int)[int_coef, ]
    hte_results <- rbind(hte_results, data.frame(
      Modifier = mod, Interaction = round(beta_int, 4),
      CI_lower = round(ci_int[1], 4), CI_upper = round(ci_int[2], 4)
    ))
    cat("  ", mod, ":", round(beta_int, 4), " (", round(ci_int[1], 4), ",", round(ci_int[2], 4), ")\n")
  }
}

# --- 3. S-Learner (Single Model) ---------------------------------------------
cat("\n=== 3. S-Learner ===\n")
d_s <- d %>%
  mutate(A_mod = A)  # Treatment as feature

m_s <- lm(Y ~ A_mod + age_centered + female + education + black + hispan +
            married + current_smoker + chronic_disease_count, data = d_s)

# Predict CATE for each individual
d_s0 <- d_s %>% mutate(A_mod = 0)
d_s1 <- d_s %>% mutate(A_mod = 1)
d_s$cate_s <- predict(m_s, newdata = d_s1) - predict(m_s, newdata = d_s0)

cat("  S-learner CATE range:", round(range(d_s$cate_s), 4), "\n")
cat("  S-learner mean CATE:", round(mean(d_s$cate_s), 4), "\n")

# --- 4. T-Learner (Two Models) -----------------------------------------------
cat("\n=== 4. T-Learner ===\n")
m_t0 <- lm(Y ~ age_centered + female + education + black + hispan +
              married + current_smoker + chronic_disease_count, data = d %>% filter(A == 0))
m_t1 <- lm(Y ~ age_centered + female + education + black + hispan +
              married + current_smoker + chronic_disease_count, data = d %>% filter(A == 1))

d$cate_t <- predict(m_t1, newdata = d) - predict(m_t0, newdata = d)
cat("  T-learner CATE range:", round(range(d$cate_t), 4), "\n")
cat("  T-learner mean CATE:", round(mean(d$cate_t), 4), "\n")

# --- 5. Subgroup Effects (GATE) ----------------------------------------------
cat("\n=== 5. Group-Specific Treatment Effects (GATE) ===\n")

# Age groups
d$age_group <- cut(d$age_centered + 65, breaks = c(0, 60, 70, 80, 100),
                   labels = c("<60", "60-70", "70-80", "80+"))

gate_results <- data.frame()
for (ag in levels(d$age_group)) {
  sub <- d %>% filter(age_group == ag)
  if (nrow(sub) > 50) {
    m_sub <- lm(Y ~ A + female + education + black + hispan +
                  married + current_smoker + chronic_disease_count, data = sub)
    gate_results <- rbind(gate_results, data.frame(
      Subgroup = paste("Age:", ag),
      N = nrow(sub),
      ATE = round(coef(m_sub)["A"], 4),
      CI_lower = round(confint(m_sub)["A", 1], 4),
      CI_upper = round(confint(m_sub)["A", 2], 4)
    ))
  }
}

# By sex
for (s in c(0, 1)) {
  sub <- d %>% filter(female == s)
  m_sub <- tryCatch(
    lm(Y ~ A + age_centered + education + black + hispan +
         married + current_smoker + chronic_disease_count, data = sub),
    error = function(e) NULL
  )
  if (!is.null(m_sub) && "A" %in% names(coef(m_sub))) {
    gate_results <- rbind(gate_results, data.frame(
      Subgroup = ifelse(s == 1, "Female", "Male"),
    N = nrow(sub),
    ATE = round(coef(m_sub)["A"], 4),
    CI_lower = round(confint(m_sub)["A", 1], 4),
    CI_upper = round(confint(m_sub)["A", 2], 4)
    ))
  }
}

print(gate_results)

# --- Summary ------------------------------------------------------------------
cat("\n=== CATE Summary ===\n")
cat("  ATE (population average):", round(ate, 4), "\n")
cat("  CATE heterogeneity (SD of individual CATEs):", round(sd(d_s$cate_s), 4), "\n")
cat("  Proportion with CATE > 0:", round(mean(d_s$cate_s > 0) * 100, 1), "%\n")

saveRDS(list(ate = ate, hte_results = hte_results, gate_results = gate_results,
             cate_s = d_s %>% select(HHIDPN, cate_s),
             cate_t = d %>% select(HHIDPN, cate_t)),
        file.path(project_root, "07_cate_hte_causal_ml", "05_results", "hte_results.rds"))
cat("\nSaved: hte_results.rds\n")
