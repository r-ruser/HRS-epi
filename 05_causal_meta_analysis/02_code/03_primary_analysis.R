# =============================================================================
# Method 05: Causal Meta-analysis / Transportability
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

cat("=== Causal Meta-analysis / Transportability ===\n")

d <- hrs %>% filter(wave %in% 9:14) %>%
  filter(!is.na(exposure_physical_activity) & !is.na(fi_core))

cat("  N:", nrow(d), "\n")

# --- Define Transport Domains ---
cat("\n=== Transport Domains ===\n")

# By birth cohort (age groups)
d <- d %>%
  mutate(
    birth_cohort = cut(age_centered + 65, breaks = c(0, 60, 70, 80, 100),
                       labels = c("1930s", "1940s", "1950s", "1960s+")),
    ses_tertile = ntile(chronic_disease_count, 3),
    ses_label = paste0("SES_T", ses_tertile),
    region = case_when(
      census_region == 1 ~ "Northeast",
      census_region == 2 ~ "Midwest",
      census_region == 3 ~ "South",
      census_region == 4 ~ "West",
      TRUE ~ "Other"
    )
  )

# --- Domain-specific estimates ---
cat("\n=== Domain-Specific Estimates ===\n")

estimate_domain <- function(data, domain_var) {
  results <- data.frame()
  domains <- unique(data[[domain_var]])
  domains <- domains[!is.na(domains)]

  for (dom in domains) {
    sub <- data %>% filter(!!sym(domain_var) == dom)
    if (nrow(sub) > 100) {
      m <- lm(fi_core ~ exposure_physical_activity + age_centered + female +
                chronic_disease_count + exposure_depression, data = sub)
      ci <- confint(m)["exposure_physical_activity", ]
      results <- rbind(results, data.frame(
        domain = paste(domain_var, "=", dom),
        N = nrow(sub),
        ATE = round(coef(m)["exposure_physical_activity"], 4),
        SE = round(summary(m)$coefficients["exposure_physical_activity", 2], 4),
        CI_lower = round(ci[1], 4),
        CI_upper = round(ci[2], 4)
      ))
    }
  }
  return(results)
}

# By birth cohort
cat("\n--- By Birth Cohort ---\n")
res_cohort <- estimate_domain(d, "birth_cohort")
print(res_cohort)

# By SES tertile
cat("\n--- By SES Tertile ---\n")
res_ses <- estimate_domain(d, "ses_label")
print(res_ses)

# By region
cat("\n--- By Region ---\n")
res_region <- estimate_domain(d, "region")
print(res_region)

# --- Naive Pooled ---
cat("\n=== Naive Pooled Estimate ===\n")
m_pooled <- lm(fi_core ~ exposure_physical_activity + age_centered + female +
                 chronic_disease_count + exposure_depression, data = d)
est_pooled <- round(coef(m_pooled)["exposure_physical_activity"], 4)
cat("  Pooled ATE:", est_pooled, "\n")

# --- Transport Weighting (to overall population) ---
cat("\n=== Transport Weighting ===\n")

# Weight each domain to match overall population distribution
overall_prop <- table(d$birth_cohort) / nrow(d)

transport_results <- data.frame()
for (dom in names(overall_prop)) {
  sub <- d %>% filter(birth_cohort == dom)
  if (nrow(sub) > 100) {
    m <- lm(fi_core ~ exposure_physical_activity + age_centered + female +
              chronic_disease_count + exposure_depression, data = sub)
    # Transport weight = overall proportion / domain proportion
    w <- overall_prop[dom] / (nrow(sub) / nrow(d))
    transport_results <- rbind(transport_results, data.frame(
      domain = dom,
      domain_ATE = round(coef(m)["exposure_physical_activity"], 4),
      weight = round(w, 3),
      weighted_ATE = round(coef(m)["exposure_physical_activity"] * w, 4)
    ))
  }
}

transport_ATE <- sum(transport_results$weighted_ATE)
cat("  Transported ATE:", round(transport_ATE, 4), "\n")
cat("  Naive pooled ATE:", est_pooled, "\n")
cat("  Difference:", round(transport_ATE - est_pooled, 4), "\n")

# --- Summary ---
cat("\n=== Summary ===\n")
summary_table <- data.frame(
  Method = c("Naive Pooled", "Transport Weighted"),
  ATE = c(est_pooled, round(transport_ATE, 4))
)
print(summary_table)

saveRDS(list(res_cohort = res_cohort, res_ses = res_ses, res_region = res_region,
             pooled = est_pooled, transported = transport_ATE,
             transport_weights = transport_results),
        file.path(project_root, "05_causal_meta_analysis", "05_results", "transport_results.rds"))
cat("\nSaved: transport_results.rds\n")
