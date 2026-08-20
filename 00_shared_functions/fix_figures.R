# =============================================================================
# Fix Figures: Fig2 (blank) + Fig12 (truncated labels) + Add SHAP plots
# =============================================================================
library(ggplot2)
library(ggsci)
library(cowplot)
library(dplyr)

source("E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS/00_shared_functions/nature_theme.R")

project_root <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"
fig_dir <- file.path(project_root, "MANUSCRIPT", "figures")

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

hrs <- readRDS(file.path(project_root, "00_shared_cohort", "hrs_frailty_long.rds"))
for (col in names(hrs)) hrs[[col]] <- as_num(hrs[[col]])

# =============================================================================
# FIXED Figure 2: Frailty Prevalence (use fi_binary + fi_core)
# =============================================================================
cat("--- Fixing Figure 2 ---\n")

# Create categories from fi_core directly
hrs <- hrs %>%
  mutate(fi_cat = case_when(
    is.na(fi_core) ~ NA_character_,
    fi_core < 0.08 ~ "Robust",
    fi_core >= 0.08 & fi_core < 0.25 ~ "Pre-frail",
    fi_core >= 0.25 & fi_core < 0.45 ~ "Mildly frail",
    fi_core >= 0.45 ~ "Moderately-Severely frail"
  ))

fi_data <- hrs %>%
  filter(!is.na(fi_cat)) %>%
  count(interview_year, fi_cat) %>%
  group_by(interview_year) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

cat("  fi_data rows:", nrow(fi_data), "\n")
cat("  Categories:", paste(unique(fi_data$fi_cat), collapse = ", "), "\n")

p2 <- ggplot(fi_data, aes(x = factor(interview_year), y = pct, fill = fi_cat)) +
  geom_bar(stat = "identity", position = "stack", width = 0.7) +
  scale_fill_manual(values = c(
    "Robust" = "#00A087",
    "Pre-frail" = "#4DBBD5",
    "Mildly frail" = "#F39B7F",
    "Moderately-Severely frail" = "#E64B35"
  ), name = "Frailty Status") +
  nature_theme +
  labs(x = "Interview Year", y = "Prevalence (%)",
       title = "Frailty Index Distribution by Wave") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "right")

ggsave(file.path(fig_dir, "fig2_frailty_prevalence.pdf"), p2,
       width = 7.2, height = 3.15, dpi = 600)
ggsave(file.path(fig_dir, "fig2_frailty_prevalence.png"), p2,
       width = 7.2, height = 3.15, dpi = 600)
cat("  Saved: fig2_frailty_prevalence.pdf/png\n")

# =============================================================================
# FIXED Figure 12: Living DAG (larger nodes, shorter labels)
# =============================================================================
cat("\n--- Fixing Figure 12 ---\n")

r12 <- readRDS(file.path(project_root, "12_living_dag", "05_results", "v1_expert_dag.rds"))

# Shorter labels
node_pos <- data.frame(
  node = c("Education", "Income", "Physical\nActivity", "Smoking", "Alcohol",
           "Chronic\nDisease", "Depression", "Cognition", "BMI",
           "Social\nIsolation", "Frailty", "Disability", "Hospital.", "Death"),
  short = c("Educ", "Income", "PA", "Smoke", "Alcohol",
            "Disease", "Depress", "Cog", "BMI",
            "Social", "Frailty", "Disabil", "Hosp", "Death"),
  x = c(1, 2, 3.5, 5, 6,
        2, 3.5, 5, 6,
        1, 3.5, 2, 5, 3.5),
  y = c(5, 4, 3.5, 3.5, 3.5,
        3, 3.5, 3.5, 2.5,
        4, 2, 1, 1, 0),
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
      confidence == "established" ~ "#E64B35",
      confidence == "probable" ~ "#4DBBD5",
      confidence == "uncertain" ~ "#8491B4",
      TRUE ~ "gray70"
    ),
    alpha_val = case_when(
      confidence == "established" ~ 0.8,
      confidence == "probable" ~ 0.6,
      confidence == "uncertain" ~ 0.4,
      TRUE ~ 0.3
    )
  ) %>%
  filter(!is.na(x_from) & !is.na(x_to))

p12 <- ggplot() +
  geom_segment(data = edges_plot,
               aes(x = x_from, y = y_from, xend = x_to, yend = y_to, color = color, alpha = alpha_val),
               arrow = arrow(length = unit(0.12, "cm"), type = "closed"),
               linewidth = 0.35) +
  scale_alpha_identity() +
  geom_point(data = node_pos, aes(x = x, y = y, fill = type), size = 4.5, color = "white", shape = 21) +
  geom_text(data = node_pos, aes(x = x, y = y, label = short),
            size = 2.2, fontface = "bold", color = "white") +
  scale_fill_manual(values = c(
    "SES" = "#3C5488", "Behavior" = "#00A087", "Disease" = "#E64B35",
    "Mental" = "#4DBBD5", "Physical" = "#F39B7F", "Social" = "#DC0000",
    "Outcome" = "#4D4D4D"
  ), name = "Node Type") +
  scale_color_identity() +
  nature_theme +
  labs(title = "Living DAG for Frailty",
       subtitle = "Red=established, Blue=probable, Grey=uncertain") +
  theme(legend.position = "bottom",
        axis.line = element_blank(), axis.ticks = element_blank(),
        axis.text = element_blank(), axis.title = element_blank(),
        plot.margin = margin(10, 10, 10, 10)) +
  coord_cartesian(xlim = c(0.5, 6.5), ylim = c(-0.5, 5.5))

ggsave(file.path(fig_dir, "fig12_living_dag.pdf"), p12,
       width = 7.2, height = 4.0, dpi = 600)
ggsave(file.path(fig_dir, "fig12_living_dag.png"), p12,
       width = 7.2, height = 4.0, dpi = 600)
cat("  Saved: fig12_living_dag.pdf/png\n")

# =============================================================================
# NEW Figure 13: SHAP-style Variable Importance
# =============================================================================
cat("\n--- Generating SHAP Figure ---\n")

r11 <- readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "05_results", "ml_models.rds"))

# Compute variable importance from linear model (SHAP approximation)
coef_table <- data.frame(
  Variable = names(coef(r11$lm))[-1],
  Coefficient = coef(r11$lm)[-1]
)

# Also compute absolute standardized importance
model_data <- readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "01_data", "model_data_ready.rds"))
features <- c("fi_core", "adl_count", "iadl_count", "exposure_cognition",
              "exposure_depression", "exposure_bmi", "chronic_disease_count", "age_centered",
              "female", "married", "current_smoker")

# Compute SHAP-like importance: |coefficient| * SD(feature)
importance_df <- data.frame()
for (v in features) {
  if (v %in% names(model_data)) {
    coef_val <- ifelse(v %in% names(coef(r11$lm)), coef(r11$lm)[v], 0)
    sd_val <- sd(model_data[[v]], na.rm = TRUE)
    importance_df <- rbind(importance_df, data.frame(
      Variable = v,
      Importance = abs(coef_val) * sd_val,
      Coefficient = coef_val
    ))
  }
}

# Sort by importance
importance_df <- importance_df %>% arrange(desc(Importance))

# Short labels
importance_df$Label <- case_when(
  importance_df$Variable == "fi_core" ~ "Frailty Index (t)",
  importance_df$Variable == "adl_count" ~ "ADL Limitations",
  importance_df$Variable == "iadl_count" ~ "IADL Limitations",
  importance_df$Variable == "exposure_cognition" ~ "Cognition",
  importance_df$Variable == "exposure_depression" ~ "Depression",
  importance_df$Variable == "exposure_bmi" ~ "BMI",
  importance_df$Variable == "chronic_disease_count" ~ "Chronic Diseases",
  importance_df$Variable == "age_centered" ~ "Age",
  importance_df$Variable == "female" ~ "Female Sex",
  importance_df$Variable == "married" ~ "Married",
  importance_df$Variable == "current_smoker" ~ "Current Smoker",
  TRUE ~ importance_df$Variable
)

p_shap <- ggplot(importance_df, aes(x = reorder(Label, Importance), y = Importance,
                                     fill = ifelse(Coefficient > 0, "Positive", "Negative"))) +
  geom_bar(stat = "identity", width = 0.7) +
  scale_fill_manual(values = c("Positive" = "#E64B35", "Negative" = "#00A087"),
                    name = "Effect Direction") +
  coord_flip() +
  nature_theme +
  labs(x = "", y = "SHAP-like Importance (|coef| × SD)",
       title = "Variable Importance for Frailty Prediction",
       subtitle = "Approximate SHAP values from linear model")

ggsave(file.path(fig_dir, "fig13_shap_importance.pdf"), p_shap,
       width = 3.5, height = 3.15, dpi = 600)
ggsave(file.path(fig_dir, "fig13_shap_importance.png"), p_shap,
       width = 3.5, height = 3.15, dpi = 600)
cat("  Saved: fig13_shap_importance.pdf/png\n")

# =============================================================================
# NEW Figure 14: SHAP beeswarm plot
# =============================================================================
cat("\n--- Generating SHAP Beeswarm ---\n")

# Compute individual SHAP values (approximation using linear model)
features_for_shap <- c("fi_core", "adl_count", "iadl_count", "exposure_cognition",
                        "exposure_depression", "exposure_bmi", "chronic_disease_count",
                        "age_centered", "female", "married", "current_smoker")

# Sample 500 individuals for visualization
set.seed(42)
sample_idx <- sample(1:nrow(model_data), min(500, nrow(model_data)))
model_sample <- model_data[sample_idx, ]

# SHAP values = coefficient * feature_value (for linear model)
shap_long <- data.frame()
for (v in features_for_shap) {
  if (v %in% names(coef(r11$lm))) {
    coef_v <- coef(r11$lm)[v]
    shap_vals <- coef_v * model_sample[[v]]

    label <- case_when(
      v == "fi_core" ~ "Frailty Index (t)",
      v == "adl_count" ~ "ADL Limitations",
      v == "iadl_count" ~ "IADL Limitations",
      v == "exposure_cognition" ~ "Cognition",
      v == "exposure_depression" ~ "Depression",
      v == "exposure_bmi" ~ "BMI",
      v == "chronic_disease_count" ~ "Chronic Diseases",
      v == "age_centered" ~ "Age",
      v == "female" ~ "Female Sex",
      v == "married" ~ "Married",
      v == "current_smoker" ~ "Current Smoker",
      TRUE ~ v
    )

    shap_long <- rbind(shap_long, data.frame(
      Variable = label,
      SHAP_value = shap_vals,
      Feature_value = model_sample[[v]]
    ))
  }
}

p_beeswarm <- ggplot(shap_long, aes(x = SHAP_value, y = reorder(Variable, abs(SHAP_value)),
                                     color = Feature_value)) +
  geom_point(alpha = 0.4, size = 0.8, position = position_jitter(height = 0.2)) +
  scale_color_viridis_c(option = "C", name = "Feature\nValue") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  nature_theme +
  labs(x = "SHAP Value (impact on predicted FI)",
       y = "",
       title = "SHAP Beeswarm Plot",
       subtitle = "Each dot = one individual; color = feature value")

ggsave(file.path(fig_dir, "fig14_shap_beeswarm.pdf"), p_beeswarm,
       width = 5.0, height = 3.5, dpi = 600)
ggsave(file.path(fig_dir, "fig14_shap_beeswarm.png"), p_beeswarm,
       width = 5.0, height = 3.5, dpi = 600)
cat("  Saved: fig14_shap_beeswarm.pdf/png\n")

cat("\n=== All Fixed Figures Generated ===\n")
