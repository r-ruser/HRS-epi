# =============================================================================
# Fix DAG arrows (thicker) + SHAP (remove empty row)
# =============================================================================
library(ggplot2)
library(dplyr)

source("E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS/00_shared_functions/nature_theme.R")

project_root <- "E:/公共数据库/7国老年数据库/HRS_FRAILTY_2026_METHODS"
fig_dir <- file.path(project_root, "MANUSCRIPT", "figures")

# =============================================================================
# FIX SHAP: Remove empty Female Sex row
# =============================================================================
cat("--- Fixing SHAP ---\n")

r11 <- readRDS(file.path(project_root, "11_causal_gnn_digital_twin", "05_results", "ml_models.rds"))
coefs <- coef(r11$lm)
coef_names <- names(coefs)

importance_df <- data.frame(
  Variable = coef_names[-1],
  Coefficient = as.numeric(coefs[-1]),
  Importance = abs(as.numeric(coefs[-1]))
) %>%
  filter(!is.na(Coefficient)) %>%  # Remove NA rows
  arrange(desc(Importance))

importance_df$Label <- case_when(
  importance_df$Variable == "fi_core_z" ~ "Frailty Index (t)",
  importance_df$Variable == "adl_count_z" ~ "ADL Limitations",
  importance_df$Variable == "iadl_count_z" ~ "IADL Limitations",
  importance_df$Variable == "cognition_z" ~ "Cognition",
  importance_df$Variable == "depression_z" ~ "Depression",
  importance_df$Variable == "bmi_z" ~ "BMI",
  importance_df$Variable == "disease_count_z" ~ "Chronic Diseases",
  importance_df$Variable == "age_z" ~ "Age",
  importance_df$Variable == "married" ~ "Married",
  importance_df$Variable == "current_smoker" ~ "Current Smoker",
  TRUE ~ importance_df$Variable
)

importance_df$Direction <- ifelse(importance_df$Coefficient > 0, "Increases FI", "Decreases FI")

p_shap <- ggplot(importance_df, aes(x = reorder(Label, Importance), y = Importance, fill = Direction)) +
  geom_bar(stat = "identity", width = 0.7, alpha = 0.85) +
  geom_text(aes(label = round(Coefficient, 4)), hjust = -0.1, size = 2.8) +
  scale_fill_manual(values = c("Increases FI" = "#E64B35", "Decreases FI" = "#00A087"),
                    name = "Effect Direction") +
  coord_flip() +
  nature_theme +
  labs(x = "", y = "Standardized Coefficient (|coef|)",
       title = "Variable Importance for Frailty Prediction",
       subtitle = "Linear model on z-scored variables; larger = more important") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.25)))

ggsave(file.path(fig_dir, "fig13_shap_importance.pdf"), p_shap, width = 5.0, height = 3.2, dpi = 600)
ggsave(file.path(fig_dir, "fig13_shap_importance.png"), p_shap, width = 5.0, height = 3.2, dpi = 600)
cat("  Saved: fig13\n")

# =============================================================================
# FIX DAG: Thick arrows + no label overlap
# =============================================================================
cat("\n--- Fixing DAG ---\n")

r12 <- readRDS(file.path(project_root, "12_living_dag", "05_results", "v1_expert_dag.rds"))

# Simpler layout: layer-based (top to bottom)
node_pos <- data.frame(
  id = c("Education", "Income", "Social_Isolation",
         "Physical_Activity", "Smoking", "Alcohol", "Chronic_Disease", "Depression", "Cognition", "BMI",
         "Frailty",
         "Disability", "Hospitalization", "Death"),
  label = c("Education", "Income", "Social\nIsolation",
            "Physical\nActivity", "Smoking", "Alcohol", "Chronic\nDisease", "Depression", "Cognition", "BMI",
            "Frailty",
            "Disability", "Hospitalization", "Death"),
  x = c(1, 3, 5,
        1, 3, 5, 7, 9, 11, 13,
        7,
        3, 7, 11),
  y = c(5, 5, 5,
        3.5, 3.5, 3.5, 3.5, 3.5, 3.5, 3.5,
        2,
        0.5, 0.5, 0.5),
  color = c("#3C5488", "#3C5488", "#DC0000",
            "#00A087", "#00A087", "#00A087", "#E64B35", "#4DBBD5", "#4DBBD5", "#F39B7F",
            "#4D4D4D",
            "#4D4D4D", "#4D4D4D", "#4D4D4D")
)

# Edges
edges_plot <- r12$edges %>%
  mutate(
    x_from = node_pos$x[match(exposure_node, node_pos$id)],
    y_from = node_pos$y[match(exposure_node, node_pos$id)],
    x_to = node_pos$x[match(outcome_node, node_pos$id)],
    y_to = node_pos$y[match(outcome_node, node_pos$id)],
    edge_color = case_when(
      confidence == "established" ~ "#E64B35",
      confidence == "probable" ~ "#4DBBD5",
      confidence == "uncertain" ~ "#8491B4",
      TRUE ~ "gray70"
    ),
    arrow_size = case_when(
      confidence == "established" ~ 0.15,
      confidence == "probable" ~ 0.12,
      TRUE ~ 0.10
    )
  ) %>%
  filter(!is.na(x_from) & !is.na(x_to))

# Plot with THICK arrows
p12 <- ggplot() +
  # Edges - THICK lines with arrows
  geom_segment(data = edges_plot,
               aes(x = x_from, y = y_from, xend = x_to, yend = y_to, color = edge_color),
               arrow = arrow(length = unit(0.2, "cm"), type = "closed", angle = 20),
               linewidth = 0.6, alpha = 0.8) +
  scale_color_identity() +
  # Nodes
  geom_point(data = node_pos, aes(x = x, y = y, fill = color), size = 4, shape = 21, color = "white", stroke = 0.5) +
  scale_fill_identity() +
  # Labels INSIDE nodes
  geom_text(data = node_pos, aes(x = x, y = y, label = label),
            size = 1.8, fontface = "bold", color = "white", lineheight = 0.85) +
  # Labels BELOW nodes (black)
  geom_text(data = node_pos, aes(x = x, y = y - 0.5, label = label),
            size = 2.5, fontface = "bold", color = "black", lineheight = 0.85) +
  nature_theme +
  labs(title = "Living DAG for Frailty",
       subtitle = "Red arrows = established | Blue = probable | Grey = uncertain") +
  theme(legend.position = "none",
        axis.line = element_blank(), axis.ticks = element_blank(),
        axis.text = element_blank(), axis.title = element_blank(),
        plot.margin = margin(10, 10, 10, 10)) +
  coord_cartesian(xlim = c(0, 14), ylim = c(-0.5, 6))

ggsave(file.path(fig_dir, "fig12_living_dag.pdf"), p12, width = 8.0, height = 5.0, dpi = 600)
ggsave(file.path(fig_dir, "fig12_living_dag.png"), p12, width = 8.0, height = 5.0, dpi = 600)
cat("  Saved: fig12_living_dag.pdf/png\n")

cat("\n=== Done ===\n")
