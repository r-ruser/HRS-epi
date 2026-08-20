# =============================================================================
# Method 10: Truncation by Death / Semi-competing Risks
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

cat("=== Truncation by Death Analysis ===\n")

# Use waves 7-14
d <- hrs %>% filter(wave %in% 7:14) %>%
  select(HHIDPN, wave, fi_core, fried_phenotype, fried_numeric,
         age_centered, female, chronic_disease_count) %>%
  filter(!is.na(fi_core) & !is.na(fried_numeric))

cat("  N:", nrow(d), "\n")
cat("  Unique individuals:", n_distinct(d$HHIDPN), "\n")

# Identify deaths: persons who appear in earlier waves but not later
persons_waves <- d %>% group_by(HHIDPN) %>%
  summarise(n_waves = n(), last_wave = max(wave), first_wave = min(wave), .groups = "drop")

# Persons with last_wave < 14 may have died or been lost to follow-up
persons_waves <- persons_waves %>%
  mutate(
    likely_dead = ifelse(last_wave < 14, 1, 0),
    waves_participated = last_wave - first_wave
  )

cat("\n  Persons with last wave < 14 (possible death/attrition):",
    sum(persons_waves$likely_dead), "\n")
cat("  Persons completing all waves:", sum(!persons_waves$likely_dead), "\n")

# --- State definitions ---
cat("\n=== State Definitions ===\n")

# Define states at each wave
d <- d %>%
  mutate(
    state = case_when(
      is.na(fried_numeric) ~ NA_character_,
      fried_numeric == 0 ~ "Robust",
      fried_numeric == 1 ~ "Prefrail",
      fried_numeric == 2 ~ "Frail",
      TRUE ~ NA_character_
    )
  )

# --- Approach 1: Survivor Analysis (ignore death) ---
cat("\n=== Approach 1: Survivor Analysis (ignore death) ===\n")

d_surv <- d %>%
  group_by(HHIDPN) %>%
  arrange(wave) %>%
  mutate(
    state_next = lead(state, 1),
    wave_next = lead(wave, 1)
  ) %>%
  filter(!is.na(state_next) & wave_next == wave + 2) %>%
  ungroup()

# Transition counts (ignoring death)
transitions_surv <- table(d_surv$state, d_surv$state_next)
cat("  Transition counts (survivor-only):\n")
print(transitions_surv)

# Transition probabilities
trans_prob_surv <- prop.table(transitions_surv, 1)
cat("\n  Transition probabilities:\n")
print(round(trans_prob_surv, 3))

# --- Approach 2: Composite Outcome ---
cat("\n=== Approach 2: Composite Outcome (frailty OR death) ===\n")

# Create composite: "bad outcome" = frail or died before next wave
d_composite <- d_surv %>%
  left_join(persons_waves %>% select(HHIDPN, likely_dead), by = "HHIDPN") %>%
  mutate(
    bad_outcome = case_when(
      state_next == "Frail" ~ 1,
      likely_dead == 1 ~ 1,
      TRUE ~ 0
    )
  )

m_composite <- glm(bad_outcome ~ state + age_centered + female + chronic_disease_count,
                    data = d_composite, family = binomial)
cat("  Composite outcome model:\n")
print(round(coef(m_composite), 4))

# --- Approach 3: Multistate Transition Counts ---
cat("\n=== Approach 3: Multistate Transition Counts ===\n")

# Full transition table including possible death (persons who drop out)
all_transitions <- data.frame()
for (w in 7:13) {
  d_t <- d %>% filter(wave == w) %>% select(HHIDPN, state)
  d_t1 <- d %>% filter(wave == w + 2) %>% select(HHIDPN, state)

  # Persons in wave t but not in wave t+1 → possibly dead
  missing_in_t1 <- setdiff(d_t$HHIDPN, d_t1$HHIDPN)

  trans <- d_t %>%
    left_join(d_t1, by = "HHIDPN", suffix = c("_t", "_t1")) %>%
    mutate(
      state_t1 = ifelse(is.na(state_t1), "Dead/Lost", state_t1)
    )

  # Add dead/lost persons
  if (length(missing_in_t1) > 0) {
    dead_rows <- data.frame(
      HHIDPN = missing_in_t1,
      state_t = d_t$state[match(missing_in_t1, d_t$HHIDPN)],
      state_t1 = "Dead/Lost"
    )
    trans <- bind_rows(trans %>% select(HHIDPN, state_t, state_t1), dead_rows)
  }

  all_transitions <- bind_rows(all_transitions, trans)
}

# Full transition table
full_trans <- table(all_transitions$state_t, all_transitions$state_t1)
cat("  Full transition counts (including death/loss):\n")
print(full_trans)

full_prob <- prop.table(full_trans, 1)
cat("\n  Full transition probabilities:\n")
print(round(full_prob, 3))

# --- Approach 4: Cumulative Incidence ---
cat("\n=== Approach 4: Cumulative State Distribution ===\n")

for (w in 7:14) {
  states_w <- d %>% filter(wave == w) %>% count(state) %>%
    mutate(pct = n / sum(n) * 100)
  cat("  Wave", w, ":\n")
  print(states_w %>% mutate(pct = round(pct, 1)))
}

# --- Bias from ignoring death ---
cat("\n=== Bias from Ignoring Death ===\n")
cat("  Survivor analysis underestimates frailty incidence\n")
cat("  because frail individuals who die are excluded\n")
cat("  This truncation biases toward the null\n")

# Save results
results <- list(
  transitions_surv = transitions_surv,
  trans_prob_surv = trans_prob_surv,
  full_trans = full_trans,
  full_prob = full_prob,
  composite_model = m_composite,
  persons_waves = persons_waves
)

saveRDS(results, file.path(project_root, "10_truncation_by_death", "05_results", "multistate_results.rds"))
cat("\nSaved: multistate_results.rds\n")
