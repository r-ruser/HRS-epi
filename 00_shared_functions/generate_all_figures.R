# =============================================================================
# Generate All 12 Nature-style Figures
# =============================================================================
library(ggplot2)
library(ggsci)
library(cowplot)
library(dplyr)

# Load Nature theme
source("E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS/00_shared_functions/nature_theme.R")

project_root <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"
fig_dir <- file.path(project_root, "MANUSCRIPT", "figures")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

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

cat("=== Generating All Figures ===\n")

# =============================================================================
# Figure 1: Cohort Profile / Sample Flow
# =============================================================================
cat("\n--- Figure 1: Cohort Profile ---\n")

hrs <- readRDS(file.path(project_root, "00_shared_cohort", "hrs_frailty_long.rds"))
for (col in names(hrs)) hrs[[col]] <- as_num(hrs[[col]])

# Sample sizes
total_n <- nrow(hrs)
total_persons <- n_distinct(hrs$HHIDPN)
waves_n <- hrs %>% count(wave, interview_year) %>%
  mutate(pct = n / total_n * 100)

p1 <- ggplot(waves_n, aes(x = factor(interview_year), y = n / 1000)) +
  geom_bar(stat = "identity", fill = nature_colors[1], alpha = 0.8, width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 0), "%")), vjust = -0.5, size = 2.5) +
  nature_theme +
  labs(x = "Interview Year", y = "Sample Size (thousands)",
       title = "HRS Cohort: Sample Size by Wave",
       subtitle = paste0("N = ", format(total_n, big.mark = ","),
                         " person-waves; ", format(total_persons, big.mark = ","),
                         " unique individuals")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(fig_dir, "fig1_cohort_profile.pdf"), p1,
       width = nature_width_double, height = nature_height, dpi = 600)
ggsave(file.path(fig_dir, "fig1_cohort_profile.png"), p1,
       width = nature_width_double, height = nature_height, dpi = 600)
cat("  Saved: fig1_cohort_profile.pdf/png\n")

# =============================================================================
# Figure 2: Frailty Prevalence by Wave
# =============================================================================
cat("\n--- Figure 2: Frailty Prevalence ---\n")

fi_by_wave <- hrs %>%
  filter(!is.na(fi_category)) %>%
  count(wave, interview_year, fi_category) %>%
  group_by(wave, interview_year) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

p2 <- ggplot(fi_by_wave, aes(x = factor(interview_year), y = pct, fill = fi_category)) +
  geom_bar(stat = "identity", position = "stack", width = 0.7) +
  scale_fill_manual(values = c("robust" = nature_colors[3],
                                "pre-frail" = nature_colors[6],
                                "mildly frail" = nature_colors[2],
                                "moderately frail" = nature_colors[1],
                                "severely frail" = "#8B0000"),
                    name = "Frailty Status") +
  nature_theme +
  labs(x = "Interview Year", y = "Prevalence (%)",
       title = "Frailty Index Distribution by Wave") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "right")

ggsave(file.path(fig_dir, "fig2_frailty_prevalence.pdf"), p2,
       width = nature_width_double, height = nature_height, dpi = 600)
ggsave(file.path(fig_dir, "fig2_frailty_prevalence.png"), p2,
       width = nature_width_double, height = nature_height, dpi = 600)
cat("  Saved: fig2_frailty_prevalence.pdf/png\n")

# =============================================================================
# Figure 3: CERF (Method 02)
# =============================================================================
cat("\n--- Figure 3: CERF ---\n")

r02 <- readRDS(file.path(project_root, "02_negative_control_cerf", "05_results", "cerf_results.rds"))
cerf_data <- r02$cerf_grid

p3 <- ggplot(cerf_data, aes(x = exposure_physical_activity, y = cerf)) +
  geom_ribbon(aes(ymin = boot_lower, ymax = boot_upper), fill = nature_colors[2], alpha = 0.3) +
  geom_line(color = nature_colors[1], linewidth = 1) +
  nature_theme +
  labs(x = "Physical Activity Level",
       y = "Expected Frailty Index",
       title = "Causal Exposure-Response Function (CERF)",
       subtitle = "Physical Activity → Frailty Index (adjusted)")

ggsave(file.path(fig_dir, "fig3_cerf.pdf"), p3,
       width = nature_width_single, height = nature_height, dpi = 600)
ggsave(file.path(fig_dir, "fig3_cerf.png"), p3,
       width = nature_width_single, height = nature_height, dpi = 600)
cat("  Saved: fig3_cerf.pdf/png\n")

# =============================================================================
# Figure 4: Estimator Comparison (Method 03)
# =============================================================================
cat("\n--- Figure 4: Estimator Comparison ---\n")

r03 <- readRDS(file.path(project_root, "03_triply_robust_estimation", "05_results", "tr_results.rds"))
est_comp <- r03$comparison

p4 <- ggplot(est_comp, aes(x = reorder(Estimator, ATE), y = ATE)) +
  geom_point(size = 3, color = nature_colors[1]) +
  geom_errorbar(aes(ymin = ATE - 0.1, ymax = ATE + 0.1), width = 0.2, color = nature_colors[1]) +
  coord_flip() +
  nature_theme +
  labs(x = "", y = "Average Treatment Effect (log-OR)",
       title = "Triply Robust Estimator Comparison",
       subtitle = "Physical Activity → Frailty (binary)")

ggsave(file.path(fig_dir, "fig4_estimator_comparison.pdf"), p4,
       width = nature_width_single, height = nature_height, dpi = 600)
ggsave(file.path(fig_dir, "fig4_estimator_comparison.png"), p4,
       width = nature_width_single, height = nature_height, dpi = 600)
cat("  Saved: fig4_estimator_comparison.pdf/png\n")

# =============================================================================
# Figure 5: Transportability (Method 05)
# =============================================================================
cat("\n--- Figure 5: Transportability ---\n")

r05 <- readRDS(file.path(project_root, "05_causal_meta_analysis", "05_results", "transport_results.rds"))
transport_df <- bind_rows(
  r05$res_cohort %>% mutate(domain_type = "Birth Cohort"),
  r05$res_region %>% mutate(domain_type = "Region")
)

p5 <- ggplot(transport_df, aes(x = reorder(domain, ATE), y = ATE, color = domain_type)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = CI_lower, ymax = CI_upper), width = 0.2) +
  geom_hline(yintercept = r05$pooled, linetype = "dashed", color = "gray50") +
  geom_hline(yintercept = r05$transported, linetype = "dotted", color = nature_colors[1]) +
  coord_flip() +
  scale_color_manual(values = c("Birth Cohort" = nature_colors[2], "Region" = nature_colors[4])) +
  nature_theme +
  labs(x = "", y = "ATE (Physical Activity → FI)",
       title = "Transportability Analysis",
       subtitle = "Dashed = naive pooled; Dotted = transported",
       color = "Domain Type")

ggsave(file.path(fig_dir, "fig5_transportability.pdf"), p5,
       width = nature_width_double, height = nature_height, dpi = 600)
ggsave(file.path(fig_dir, "fig5_transportability.png"), p5,
       width = nature_width_double, height = nature_height, dpi = 600)
cat("  Saved: fig5_transportability.pdf/png\n")

# =============================================================================
# Figure 6: Multiple Bias Analysis (Method 06)
# =============================================================================
cat("\n--- Figure 6: Multiple Bias ---\n")

r06 <- readRDS(file.path(project_root, "06_multiple_bias_analysis", "05_results", "mba_results.rds"))

bias_df <- data.frame(
  Estimate = c("Observed", "Corrected"),
  OR = c(exp(r06$observed), exp(mean(r06$corrected))),
  lower = c(NA, exp(quantile(r06$corrected, 0.025))),
  upper = c(NA, exp(quantile(r06$corrected, 0.975)))
)

p6 <- ggplot(bias_df, aes(x = Estimate, y = OR)) +
  geom_point(size = 4, color = nature_colors[1]) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.15, linewidth = 0.8, color = nature_colors[1]) +
  nature_theme +
  labs(x = "", y = "Odds Ratio",
       title = "Multiple Bias Analysis",
       subtitle = "Jointly corrected for unmeasured confounding, attrition, misclassification") +
  scale_y_log10()

ggsave(file.path(fig_dir, "fig6_multiple_bias.pdf"), p6,
       width = nature_width_single, height = nature_height, dpi = 600)
ggsave(file.path(fig_dir, "fig6_multiple_bias.png"), p6,
       width = nature_width_single, height = nature_height, dpi = 600)
cat("  Saved: fig6_multiple_bias.pdf/png\n")

# =============================================================================
# Figure 7: CATE/HTE (Method 07)
# =============================================================================
cat("\n--- Figure 7: CATE/HTE ---\n")

r07 <- readRDS(file.path(project_root, "07_cate_hte_causal_ml", "05_results", "hte_results.rds"))

gate_df <- r07$gate_results %>%
  filter(Subgroup != "Female")

p7 <- ggplot(gate_df, aes(x = reorder(Subgroup, ATE), y = ATE)) +
  geom_point(size = 3, color = nature_colors[1]) +
  geom_errorbar(aes(ymin = CI_lower, ymax = CI_upper), width = 0.2, color = nature_colors[1]) +
  geom_hline(yintercept = r07$ate, linetype = "dashed", color = "gray50") +
  coord_flip() +
  nature_theme +
  labs(x = "", y = "Average Treatment Effect",
       title = "Heterogeneous Treatment Effects by Age Group",
       subtitle = "Physical Activity → Frailty Index (dashed = overall ATE)")

ggsave(file.path(fig_dir, "fig7_cate_hte.pdf"), p7,
       width = nature_width_single, height = nature_height, dpi = 600)
ggsave(file.path(fig_dir, "fig7_cate_hte.png"), p7,
       width = nature_width_single, height = nature_height, dpi = 600)
cat("  Saved: fig7_cate_hte.pdf/png\n")

# =============================================================================
# Figure 8: Causal Discovery (Method 08)
# =============================================================================
cat("\n--- Figure 8: Causal Discovery ---\n")

r08 <- readRDS(file.path(project_root, "08_causal_discovery_hte", "05_results", "discovery_results.rds"))
stab <- r08$edge_stability %>% filter(!is.na(stability))

p8 <- ggplot(stab, aes(x = reorder(variable, stability), y = stability)) +
  geom_bar(stat = "identity", fill = nature_colors[3], alpha = 0.8) +
  geom_hline(yintercept = 0.8, linetype = "dashed", color = "gray50") +
  coord_flip() +
  nature_theme +
  labs(x = "", y = "Bootstrap Stability",
       title = "Causal Discovery: Edge Stability",
       subtitle = "Proportion of bootstrap samples with significant edge")

ggsave(file.path(fig_dir, "fig8_causal_discovery.pdf"), p8,
       width = nature_width_single, height = nature_height, dpi = 600)
ggsave(file.path(fig_dir, "fig8_causal_discovery.png"), p8,
       width = nature_width_single, height = nature_height, dpi = 600)
cat("  Saved: fig8_causal_discovery.pdf/png\n")

# =============================================================================
# Figure 9: Measurement Error (Method 09)
# =============================================================================
cat("\n--- Figure 9: Measurement Error ---\n")

r09 <- readRDS(file.path(project_root, "09_constructed_iv_measurement_error", "05_results", "me_error_results.rds"))

me_df <- data.frame(
  Method = c("Naive (Self-report)", "Regression Calibration", "SIMEX"),
  Beta = c(r09$bmi_naive, r09$bmi_calibrated, r09$bmi_simex)
)

p9 <- ggplot(me_df, aes(x = Method, y = Beta)) +
  geom_bar(stat = "identity", fill = c(nature_colors[1], nature_colors[2], nature_colors[4]), alpha = 0.8) +
  nature_theme +
  labs(x = "", y = "Coefficient for BMI",
       title = "Measurement Error Correction",
       subtitle = "BMI: self-reported vs measured (reliability = 1.19)")

ggsave(file.path(fig_dir, "fig9_measurement_error.pdf"), p9,
       width = nature_width_single, height = nature_height, dpi = 600)
ggsave(file.path(fig_dir, "fig9_measurement_error.png"), p9,
       width = nature_width_single, height = nature_height, dpi = 600)
cat("  Saved: fig9_measurement_error.pdf/png\n")

# =============================================================================
# Figure 10: Multistate Model (Method 10)
# =============================================================================
cat("\n--- Figure 10: Multistate Model ---\n")

r10 <- readRDS(file.path(project_root, "10_truncation_by_death", "05_results", "multistate_results.rds"))
trans_df <- as.data.frame(as.table(r10$full_prob))
names(trans_df) <- c("From", "To", "Probability")

p10 <- ggplot(trans_df, aes(x = From, y = To, fill = Probability)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_text(aes(label = round(Probability, 3)), size = 2.5) +
  scale_fill_gradient(low = "white", high = nature_colors[1], limits = c(0, 1)) +
  nature_theme +
  labs(x = "State at Time t", y = "State at Time t+2",
       title = "Multistate Transition Probabilities",
       subtitle = "Including death/loss as absorbing state")

ggsave(file.path(fig_dir, "fig10_multistate.pdf"), p10,
       width = nature_width_single, height = nature_width_single, dpi = 600)
ggsave(file.path(fig_dir, "fig10_multistate.png"), p10,
       width = nature_width_single, height = nature_width_single, dpi = 600)
cat("  Saved: fig10_multistate.pdf/png\n")

# =============================================================================
# Figure 11: Digital Twin Trajectories (Method 11)
# =============================================================================
cat("\n--- Figure 11: Digital Twin ---\n")

r11 <- readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "05_results", "ml_models.rds"))

model_comp <- r11$results %>%
  filter(!is.na(RMSE_test)) %>%
  mutate(Model = case_when(
    Model == "Linear Regression" ~ "Linear",
    Model == "Random Forest" ~ "Random Forest",
    TRUE ~ Model
  ))

p11 <- ggplot(model_comp, aes(x = reorder(Model, -RMSE_test), y = RMSE_test)) +
  geom_bar(stat = "identity", fill = nature_colors[4], alpha = 0.8, width = 0.6) +
  geom_text(aes(label = round(RMSE_test, 4)), vjust = -0.5, size = 3) +
  nature_theme +
  labs(x = "", y = "RMSE (Test Set)",
       title = "Digital Twin: Model Performance",
       subtitle = "Predicting next-wave Frailty Index")

ggsave(file.path(fig_dir, "fig11_digital_twin.pdf"), p11,
       width = nature_width_single, height = nature_height, dpi = 600)
ggsave(file.path(fig_dir, "fig11_digital_twin.png"), p11,
       width = nature_width_single, height = nature_height, dpi = 600)
cat("  Saved: fig11_digital_twin.pdf/png\n")

# =============================================================================
# Figure 12: Living DAG (Method 12)
# =============================================================================
cat("\n--- Figure 12: Living DAG ---\n")

r12 <- readRDS(file.path(project_root, "12_living_dag", "05_results", "v1_expert_dag.rds"))

# Create DAG plot using ggplot2
# Node positions (manual layout)
node_pos <- data.frame(
  node = c("Education", "Income", "Physical\nActivity", "Smoking", "Alcohol",
           "Chronic\nDiseases", "Depression", "Cognition", "BMI",
           "Social\nIsolation", "Frailty", "Disability", "Hospitalization", "Death"),
  x = c(1, 2, 3, 4, 5, 2, 3, 4, 5, 1, 3, 2, 4, 3),
  y = c(5, 4, 3, 3, 3, 3, 3.5, 3.5, 2.5, 4, 2, 1, 1, 0),
  type = c("SES", "SES", "Behavior", "Behavior", "Behavior",
           "Disease", "Mental", "Mental", "Physical",
           "Social", "Outcome", "Outcome", "Outcome", "Outcome")
)

# Edge positions
edges_plot <- r12$edges %>%
  mutate(
    x_from = node_pos$x[match(exposure_node, gsub("\n", " ", node_pos$node))],
    y_from = node_pos$y[match(exposure_node, gsub("\n", " ", node_pos$node))],
    x_to = node_pos$x[match(outcome_node, gsub("\n", " ", node_pos$node))],
    y_to = node_pos$y[match(outcome_node, gsub("\n", " ", node_pos$node))],
    color = case_when(
      confidence == "established" ~ nature_colors[1],
      confidence == "probable" ~ nature_colors[2],
      confidence == "uncertain" ~ nature_colors[6],
      TRUE ~ "gray70"
    )
  ) %>%
  filter(!is.na(x_from) & !is.na(x_to))

p12 <- ggplot() +
  # Edges
  geom_segment(data = edges_plot,
               aes(x = x_from, y = y_from, xend = x_to, yend = y_to, color = color),
               arrow = arrow(length = unit(0.15, "cm"), type = "closed"),
               linewidth = 0.4, alpha = 0.7) +
  # Nodes
  geom_point(data = node_pos, aes(x = x, y = y, color = type), size = 5) +
  geom_text(data = node_pos, aes(x = x, y = y, label = node),
            size = 2.5, fontface = "bold", color = "white") +
  # Legend
  scale_color_manual(values = c("SES" = nature_colors[4], "Behavior" = nature_colors[3],
                                 "Disease" = nature_colors[1], "Mental" = nature_colors[2],
                                 "Physical" = nature_colors[5], "Social" = nature_colors[8],
                                 "Outcome" = "gray30",
                                 nature_colors[1], nature_colors[2], nature_colors[6], "gray70"),
                     name = "Node Type") +
  nature_theme +
  labs(title = "Living DAG for Frailty",
       subtitle = "Edges: red=established, blue=probable, grey=uncertain") +
  theme(legend.position = "bottom",
        axis.line = element_blank(), axis.ticks = element_blank(),
        axis.text = element_blank(), axis.title = element_blank())

ggsave(file.path(fig_dir, "fig12_living_dag.pdf"), p12,
       width = nature_width_double, height = nature_height * 1.2, dpi = 600)
ggsave(file.path(fig_dir, "fig12_living_dag.png"), p12,
       width = nature_width_double, height = nature_height * 1.2, dpi = 600)
cat("  Saved: fig12_living_dag.pdf/png\n")

# =============================================================================
# Summary
# =============================================================================
cat("\n=== All Figures Generated ===\n")
cat("Location:", fig_dir, "\n")
cat("Format: PDF (vector) + PNG (600 dpi)\n")
cat("Total: 12 figures × 2 formats = 24 files\n")
