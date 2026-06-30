# Custom ggplot theme for cleaner faceted figures
# Designed for publication-quality multi-panel plots:
# - soft facet headers
# - subtle panel separation
# - minimal grid clutter
# - light background for readability

facet_theme_nice <- 
  theme(strip.background = element_rect(fill = "grey92", color = NA),
        strip.text = element_text(size = 8, face = "bold",  margin = margin(t = 1.2, b = 1)),
        panel.spacing = unit(1, "lines"),
        panel.border = element_rect(color = "grey70", fill = NA, linewidth = 0.5),
        panel.grid.major = element_line(color = "grey92", linewidth = 0.3),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = "grey98", color = NA),
        legend.title = element_text(size = 8))