# =============================================================================
# Nature-style Theme and Color Palette for HRS Frailty Project
# =============================================================================
library(ggplot2)
library(ggsci)

# Nature-style base theme
nature_theme <- theme_classic(base_size = 8) +
  theme(
    # Font
    text = element_text(family = "sans", size = 8),
    axis.title = element_text(size = 8, face = "bold"),
    axis.text = element_text(size = 7, color = "black"),
    axis.line = element_line(linewidth = 0.3, color = "black"),
    axis.ticks = element_line(linewidth = 0.3, color = "black"),

    # Legend
    legend.text = element_text(size = 7),
    legend.title = element_text(size = 8, face = "bold"),
    legend.key.size = unit(0.3, "cm"),
    legend.background = element_blank(),

    # Strip (facet labels)
    strip.text = element_text(size = 8, face = "bold"),
    strip.background = element_blank(),

    # Panel
    panel.border = element_rect(linewidth = 0.3, fill = NA),
    panel.grid = element_blank(),

    # Plot
    plot.title = element_text(size = 9, face = "bold", hjust = 0),
    plot.subtitle = element_text(size = 8, hjust = 0),
    plot.margin = margin(5, 5, 5, 5)
  )

# Nature color palettes
nature_colors <- c(
  "#E64B35",  # Nature red
  "#4DBBD5",  # cyan
  "#00A087",  # teal
  "#3C5488",  # navy
  "#F39B7F",  # salmon
  "#8491B4",  # blue-grey
  "#91D1C2",  # mint
  "#DC0000",  # red
  "#7E6148",  # brown
  "#B09C85"   # tan
)

# Figure size for Nature (single column: 89mm, double: 183mm)
nature_width_single <- 89 / 25.4  # inches
nature_width_double <- 183 / 25.4
nature_height <- 80 / 25.4

cat("Nature theme loaded\n")
