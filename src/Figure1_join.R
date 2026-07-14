# This code brings together three temperature plots 
library(cowplot)

source('src/1_MetData.r') # get p.met
source('src/functions/ratefunction.r') # get p.rate
source('src/1_tempplots.R') # get p.tiles 

left <- plot_grid(p.rate, p.met, ncol = 1, labels = c("(a)", "(b)"), label_size = 8)

plot_grid(
  left,
  p.tiles,
  ncol = 2,
  labels = c("", "(c)"),
  label_size = 8
)

ggsave('figures/Fig1_templots.png', width = 6.5, height = 5, dpi = 500)


double <- plot_grid(p.met, p.tiles, rel_heights = c(1,2), ncol = 1, labels = c("(a)", "(b)"), label_size = 8); double
ggsave('figures/Fig2_templots.png', width = 3.25, height = 5, dpi = 500)

ggsave(plot = p.rate, filename = 'figures/Fig1_rateplot.png', width = 3.25, height = 2.5, dpi = 500)
