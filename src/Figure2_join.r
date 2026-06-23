# This code brings together three temperature plots 
library(cowplot)

source('src/2_TTD.R') # get p.ttd
source('src/2_survival.R') # get p.hazard
source('src/2_tempplots.R') # get p.tiles 

facet_theme_nice <- 
  theme(strip.background = element_rect(fill = "grey92", color = NA),
    strip.text = element_text(size = 8, face = "bold",  margin = margin(t = 1.2, b = 1)),
    panel.spacing = unit(1, "lines"),
    panel.border = element_rect(color = "grey70", fill = NA, linewidth = 0.5),
    panel.grid.major = element_line(color = "grey92", linewidth = 0.3),
    panel.grid.minor = element_blank(),
    panel.background = element_rect(fill = "grey98", color = NA))

plot_grid(
  p.ttd + facet_theme_nice + theme(axis.title.x = element_blank(), legend.position = 'none'),
  p.hazard + facet_theme_nice + theme(axis.title.x = element_blank(), legend.key.width = unit(0.3,'cm')),
  p.mass + facet_theme_nice + theme(legend.position = 'none'),
  ncol = 1,
  labels = c("(a)","(b)", "(c)"),
  label_size = 8,
  align = 'v'
)

ggsave('figures/Fig2_ttd.png', width = 6.5, height = 5, dpi = 500)

