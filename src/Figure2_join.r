# This code brings together three temperature plots 
library(cowplot)

source('src/2_TTD.R') # get p.ttd
source('src/2_hazard.R') # get p.hazard
source('src/2_mass.R') # get p.tiles 
source('src/functions/facet_theme_nice.R')

plot_grid(
  p.ttd + facet_theme_nice + theme(axis.title.x = element_blank(), legend.position = 'none'),
  p.hazard.sdtemp + facet_theme_nice + theme(axis.title.x = element_blank(), legend.key.width = unit(0.3,'cm')),
  p.mass + facet_theme_nice + theme(legend.position = 'none'),
  ncol = 1,
  labels = c("(a)","(b)", "(c)"),
  label_size = 8,
  align = 'v'
)

ggsave('figures/Fig2_ttd.png', width = 5.5, height = 5, dpi = 500)

