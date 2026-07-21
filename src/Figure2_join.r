# This code brings together three temperature plots 
library(cowplot)

source('src/2_MetData.R') # get p.met
source('src/2_tempplots.R') # get p.tiles 

double <- plot_grid(p.met, p.tiles, rel_heights = c(1,2), ncol = 1, 
                    labels = c("(a)", "(b)"), label_size = 8); double
ggsave(plot = double, 'figures/Fig2_templots.png', width = 3.25, 
       height = 5, dpi = 500)
