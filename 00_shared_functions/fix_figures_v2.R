# =============================================================================
# Fix SHAP + DAG figures
# =============================================================================
library(ggplot2)
library(ggsci)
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

# =============================================================================
# FIXED Figure 13: SHAP Importance (use absolute standardized coefficients)
# =============================================================================
cat("--- Fixing SHAP Figure ---\n")

r11 <- readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "05_results", "ml_models.rds"))
model_data <- readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "01_data", "model_data_ready.rds"))

# Get coefficients (model was fit on z-scored data)
coefs <- coef(r11$lm)
coef_names <- names(coefs)

# Feature importance = |coefficient| (since data is already z-scored)
importance_df <- data.frame(
  Variable = coef_names[-1],  # exclude intercept
  Coefficient = as.numeric(coefs[-1]),
  Importance = abs(as.numeric(coefs[-1]))
) %>%
  arrange(desc(Importance))

# Map to readable labels
importance_df$Label <- case_when(
  importance_df$Variable == "fi_core_z" ~ "Frailty Index (t)",
  importance_df$Variable == "adl_count_z" ~ "ADL Limitations",
  importance_df$Variable == "iadl_count_z" ~ "IADL Limitations",
  importance_df$Variable == "cognition_z" ~ "Cognition",
  importance_df$Variable == "depression_z" ~ "Depression",
  importance_df$Variable == "bmi_z" ~ "BMI",
  importance_df$Variable == "disease_count_z" ~ "Chronic Diseases",
  importance_df$Variable == "age_z" ~ "Age",
  importance_df$Variable == "female" ~ "Female Sex",
  importance_df$Variable == "married" ~ "Married",
  importance_df$Variable == "current_smoker" ~ "Current Smoker",
  TRUE ~ importance_df$Variable
)

importance_df$Direction <- ifelse(importance_df$Coefficient > 0, "Increases FI", "Decreases FI")

cat("  Importance values:\n")
print(importance_df %>% select(Label, Coefficient, Importance, Direction))

# Create SHAP importance plot
p_shap <- ggplot(importance_df, aes(x = reorder(Label, Importance), y = Importance,
                                     fill = Direction)) +
  geom_bar(stat = "identity", width = 0.7, alpha = 0.85) +
  geom_text(aes(label = round(Coefficient, 4)), hjust = -0.1, size = 2.5) +
  scale_fill_manual(values = c("Increases FI" = "#E64B35", "Decreases FI" = "#00A087"),
                    name = "Effect Direction") +
  coord_flip() +
  nature_theme +
  labs(x = "", y = "Standardized Coefficient (|coef|)",
       title = "Variable Importance for Frailty Prediction",
       subtitle = "Linear model on z-scored variables; larger = more important") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.3)))

ggsave(file.path(fig_dir, "fig13_shap_importance.pdf"), p_shap,
       width = 5.0, height = 3.5, dpi = 600)
ggsave(file.path(fig_dir, "fig13_shap_importance.png"), p_shap,
       width = 5.0, height = 3.5, dpi = 600)
cat("  Saved: fig13_shap_importance.pdf/png\n")

# =============================================================================
# FIXED Figure 14: SHAP Beeswarm
# =============================================================================
cat("\n--- Fixing SHAP Beeswarm ---\n")

features_for_shap <- c("fi_core_z", "adl_count_z", "iadl_count_z", "cognition_z",
                        "depression_z", "bmi_z", "disease_count_z", "age_z",
                        "married", "current_smoker")

set.seed(42)
sample_idx <- sample(1:nrow(model_data), min(500, nrow(model_data)))
model_sample <- model_data[sample_idx, ]

shap_long <- data.frame()
for (v in features_for_shap) {
  if (v %in% names(coefs) && !is.na(coefs[v])) {
    coef_v <- as.numeric(coefs[v])
    shap_vals <- coef_v * model_sample[[v]]

    label <- case_when(
      v == "fi_core_z" ~ "Frailty Index (t)",
      v == "adl_count_z" ~ "ADL Limitations",
      v == "iadl_count_z" ~ "IADL Limitations",
      v == "cognition_z" ~ "Cognition",
      v == "depression_z" ~ "Depression",
      v == "bmi_z" ~ "BMI",
      v == "disease_count_z" ~ "Chronic Diseases",
      v == "age_z" ~ "Age",
      v == "married" ~ "Married",
      v == "current_smoker" ~ "Current Smoker",
      TRUE ~ v
    )

    shap_long <- rbind(shap_long, data.frame(
      Variable = label,
      SHAP_value = as.numeric(shap_vals),
      Feature_value = as.numeric(model_sample[[v]])
    ))
  }
}

# Remove NAs
shap_long <- shap_long %>% filter(!is.na(SHAP_value))

p_beeswarm <- ggplot(shap_long, aes(x = SHAP_value, y = reorder(Variable, abs(SHAP_value)),
                                     color = Feature_value)) +
  geom_point(alpha = 0.5, size = 0.9, position = position_jitter(height = 0.15, seed = 42)) +
  scale_color_viridis_c(option = "C", name = "Feature\nValue") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  nature_theme +
  labs(x = "SHAP Value (impact on predicted FI)",
       y = "",
       title = "SHAP Beeswarm Plot",
       subtitle = "Each dot = one individual; color = feature value")

ggsave(file.path(fig_dir, "fig14_shap_beeswarm.pdf"), p_beeswarm,
       width = 5.5, height = 3.5, dpi = 600)
ggsave(file.path(fig_dir, "fig14_shap_beeswarm.png"), p_beeswarm,
       width = 5.5, height = 3.5, dpi = 600)
cat("  Saved: fig14_shap_beeswarm.pdf/png\n")

# =============================================================================
# FIXED Figure 12: Living DAG (black text BELOW nodes)
# =============================================================================
cat("\n--- Fixing Living DAG ---\n")

r12 <- readRDS(file.path(project_root, "12_living_dag", "05_results", "v1_expert_dag.rds"))

# Node positions - wider spacing, clear labels
node_pos <- data.frame(
  label = c("Education", "Income", "Physical\nActivity", "Smoking", "Alcohol",
            "Chronic\nDisease", "Depression", "Cognition", "BMI",
            "Social\nIsolation", "Frailty", "Disability", "Hospitalization", "Death"),
  x = c(1, 2.5, 4, 5.5, 7,
        2.5, 4, 5.5, 7,
        1, 4, 2.5, 5.5, 4),
  y = c(6, 5, 4.5, 4.5, 4.5,
        3.5, 4, 4, 3,
        5, 2, 0.5, 0.5, -1),
  type = c("SES", "SES", "Behavior", "Behavior", "Behavior",
           "Disease", "Mental", "Mental", "Physical",
           "Social", "Outcome", "Outcome", "Outcome", "Outcome"),
  color = c("#3C5488", "#3C5488", "#00A087", "#00A087", "#00A087",
            "#E64B35", "#4DBBD5", "#4DBBD5", "#F39B7F",
            "#DC0000", "#4D4D4D", "#4D4D4D", "#4D4D4D", "#4D4D4D")
)

# Short labels for inside nodes
node_pos$short <- c("Educ", "Income", "PA", "Smoke", "Alcohol",
                     "Disease", "Depress", "Cog", "BMI",
                     "Social", "Frailty", "Disabil", "Hosp", "Death")

# Edge data
edges_plot <- r12$edges %>%
  mutate(
    x_from = node_pos$x[match(exposure_node, gsub("\n", " ", node_pos$label))],
    y_from = node_pos$y[match(exposure_node, gsub("\n", " ", node_pos$label))],
    x_to = node_pos$x[match(outcome_node, gsub("\n", " ", node_pos$label))],
    y_to = node_pos$y[match(outcome_node, gsub("\n", " ", node_pos$label))],
    edge_color = case_when(
      confidence == "established" ~ "#E64B35",
      confidence == "probable" ~ "#4DBBD5",
      confidence == "uncertain" ~ "#8491B4",
      TRUE ~ "gray70"
    )
  ) %>%
  filter(!is.na(x_from) & !is.na(x_to))

p12 <- ggplot() +
  # Edges first (behind nodes)
  geom_segment(data = edges_plot,
               aes(x = x_from, y = y_from, xend = x_to, yend = y_to, color = edge_color),
               arrow = arrow(length = unit(0.1, "cm"), type = "closed"),
               linewidth = 0.35, alpha = 0.6) +
  scale_color_identity() +
  # Nodes (filled circles)
  geom_point(data = node_pos, aes(x = x, y = y, fill = color), size = 5, shape = 21, color = "white", stroke = 0.5) +
  scale_fill_identity() +
  # Labels INSIDE nodes (white, small)
  geom_text(data = node_pos, aes(x = x, y = y, label = short),
            size = 2.0, fontface = "bold", color = "white") +
  # Labels BELOW nodes (black, larger, readable)
  geom_text(data = node_pos, aes(x = x, y = y - 0.55, label = label),
            size = 2.8, fontface = "bold", color = "black", lineheight = 0.9) +
  nature_theme +
  labs(title = "Living DAG for Frailty",
       subtitle = "Red=established, Blue=probable, Grey=uncertain") +
  theme(legend.position = "none",
        axis.line = element_blank(), axis.ticks = element_blank(),
        axis.text = element_blank(), axis.title = element_blank(),
        plot.margin = margin(15, 15, 15, 15)) +
  coord_cartesian(xlim = c(0, 8), ylim = c(-2, 7))

ggsave(file.path(fig_dir, "fig12_living_dag.pdf"), p12,
       width = 7.2, height = 5.0, dpi = 600)
ggsave(file.path(fig_dir, "fig12_living_dag.png"), p12,
       width = 7.2, height = 5.0, dpi = 600)
cat("  Saved: fig12_living_dag.pdf/png\n")

# Add legend separately
legend_df <- data.frame(
  Type = c("SES", "Behavior", "Disease", "Mental", "Physical", "Social", "Outcome"),
  Color = c("#3C5488", "#00A087", "#E64B35", "#4DBBD5", "#F39B7F", "#DC0000", "#4D4D4D")
)

p_legend <- ggplot(legend_df, aes(x = Type, y = 1, fill = Color)) +
  geom_tile(width = 0.8, height = 0.5) +
  scale_fill_identity() +
  geom_text(aes(label = Type), size = 3, fontface = "bold") +
  theme_void() +
  labs(title = "Node Types") +
  theme(plot.title = element_text(size = 9, face = "bold", hjust = 0.5))

ggsave(file.path(fig_dir, "fig12_legend.pdf"), p_legend, width = 5, height = 1, dpi = 600)
ggsave(file.path(fig_dir, "fig12_legend.png"), p_legend, width = 5, height = 1, dpi = 600)
cat("  Saved: fig12_legend.pdf/png\n")

cat("\n=== All figures fixed ===\n")
