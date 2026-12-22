################ Figure 5: Structural equation model (Lil Chillaz) ################
# Fits the SEM (High variability -> tadpole size & survival -> periphyton ->
# chlorophyll-a) and plots the path diagram. Model fitting and the
# interpretation summary live in src/functions/SEM_Analysis.R (creates `fit`
# and `p.sem`).
library(tidyverse)

source('src/functions/SEM_Analysis.R')

p.sem + theme(plot.margin = margin(t = 5, r = 5, b = 5, l = 5))

ggsave('figures/Fig5_SEM.png', width = 5.5, height = 3, dpi = 500,
       bg = 'white')
