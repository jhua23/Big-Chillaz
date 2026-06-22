# This code brings together three temperature plots 
library(cowplot)

source('src/2_TTD.R') # get p.ttd
source('src/2_survival.R') # get p.hazard
source('src/2_tempplots.R') # get p.tiles 

plot_grid(
  p.ttd + theme(axis.title.x = element_blank(), legend.position = 'none'),
  p.hazard + theme(axis.title.x = element_blank(), legend.key.width = unit(0.3,'cm')),
  p.mass + theme(legend.position = 'none'),
  ncol = 1,
  labels = c("(a)","(b)", "(c)"),
  label_size = 8,
  align = 'v'
)

ggsave('figures/Fig2_ttd.png', width = 6.5, height = 5, dpi = 500)
