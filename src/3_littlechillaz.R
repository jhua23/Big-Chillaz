source('src/SEM_Analysis.R')
source('src/functions/facet_theme_nice.R')

########################### Load little chillaz mass data ###########################
lc.mass = read_csv('Data/lilchillaz_mass_take downs.csv') |> 
  rename(Bucket_location = bucket, date_mass = date) |> 
  mutate(Bucket_location = as.numeric(Bucket_location)) |> 
  mutate(mass_g = if_else(mass_g > 0.25, mass_g/10, mass_g))

color_3H = '#C13639'
color_3L = '#B3D5E7'

########################### Load little chillaz data ###########################
lc = read_csv('Data/LilChillaz_Microcosms_Water_quality_Phyto_Periphyton_Tadpole.csv') |>
  mutate(periphyton_mass_mg = if_else(Temp_variability_trt == 'Background',
                                      periphyton_mass_mg*2, periphyton_mass_mg)) |>
  mutate(ending_density = if_else(Temp_variability_trt == 'Background' & destructive_sample ==1,
                                  0, ending_density)) |>
  group_by(Temp_variability_trt, Bucket_location, date) |> # get rid of replicate samples
  summarise_all(first) |> 
  group_by(Bucket_location) |> 
  filter(n() > 2)
  
dup.buckets = lc |> group_by(Bucket_location) |> 
  filter(sum(destructive_sample) > 1) # what to do with bucket 28? 
destruction = lc |> 
  filter(destructive_sample == 1) 
destruction |> 
  count(date, Temp_variability_trt)
destruction |> 
  count(Temp_variability_trt) |> 
  filter(n > 1)

################ Chlorophyll concentrations through time ################

p.chl = ggplot(lc) +
  geom_point(aes(x = day_since_start, y = Chl_ug.l, fill = Temp_variability_trt),
             alpha = 0.5, size = 0.6, shape = 21, linewidth = 0.2) +
  geom_smooth(aes(x = day_since_start, y = Chl_ug.l, col = Temp_variability_trt, 
                  group = Temp_variability_trt), alpha = 0.1) +
  geom_smooth(aes(x = day_since_start, y = Chl_ug.l, col = Temp_variability_trt,
                  group = Temp_variability_trt), se = FALSE) +

  scale_color_manual(values = c('grey',color_3H, color_3L), 'Treatment') +
  scale_fill_manual(values = c('grey',color_3H, color_3L), 'Treatment') +
  ylab('Chl-a (µg/L)') +
  xlab('Days in microcosm') + xlim(0,45) +
  facet_wrap(~NaCl,
             labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  theme_bw(base_size = 9); p.chl

################ Tadpole mortality through time ################
tadpole.mortality = lc |> 
  filter(Temp_variability_trt %in% c('High', 'Low')) |> 
  filter(!is.na(ending_density)) |> 
  bind_rows(lc |>
              filter(Temp_variability_trt %in% c('High', 'Low')) |> 
              distinct(Bucket_location, Temp_variability_trt, NaCl) |>
              mutate(day_since_start = 0,
                     ending_density = 8)) |>
  arrange(Bucket_location, day_since_start)

tadpole.mortality.median = tadpole.mortality |> 
  group_by(Temp_variability_trt, NaCl, day_since_start) |> 
  summarise(ending_density = median(ending_density))

p.tadpole = tadpole.mortality |> 
  ggplot() +
  geom_path(data = tadpole.mortality.median, 
            aes(x = day_since_start, y = 100*ending_density/8,
                col = Temp_variability_trt), linetype = 2) +
  # geom_path(aes(x = day_since_start, y = ending_density, col = as.factor(NaCl), group = Bucket_location)) +
  geom_boxplot(aes(x = day_since_start,
                   y = 100*ending_density/8, fill = Temp_variability_trt, 
                   group = interaction(day_since_start, Temp_variability_trt)),
               position = "identity", linewidth = 0.3) +
  geom_point(aes(x = day_since_start,
                 y = 100*ending_density/8, fill = Temp_variability_trt), shape = 21) +
  scale_fill_manual(values = c(color_3H, color_3L), name = 'Treatment') +
  scale_color_manual(values = c(color_3H, color_3L), name = 'Treatment') +
  ylab('Tadpoles alive (%)') +
  xlab('Days in microcosm') + xlim(0,45) +
  facet_wrap(~NaCl,
             labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  theme_bw(base_size = 9)


################ Periphyton growth through time ################
periphyton.mass = lc |> filter(!is.na(periphyton_mass_mg)) |> 
  bind_rows(lc |>
              # filter(Temp_variability_trt == "Background") |>
              distinct(Bucket_location, Temp_variability_trt, NaCl) |>
              mutate(day_since_start = 0,
                     periphyton_mass_mg = 0)) |>
  arrange(Bucket_location, day_since_start) 

periphyton.mass.median = periphyton.mass |> 
  group_by(Temp_variability_trt, NaCl, day_since_start) |> 
  summarise(periphyton_mass_mg = median(periphyton_mass_mg)) |> 
  filter(Temp_variability_trt != 'Background')

p.periphyton = periphyton.mass |> 
  ggplot() +
  geom_path(data = periphyton.mass.median, 
            aes(x = day_since_start, y = periphyton_mass_mg,
                col = Temp_variability_trt), linetype = 2) +
  geom_boxplot(aes(x = day_since_start,
                   y = periphyton_mass_mg, fill = Temp_variability_trt, 
                   group = interaction(day_since_start, Temp_variability_trt)),
                  position = "identity", linewidth = 0.3) +
  geom_point(aes(x = day_since_start,
                 y = periphyton_mass_mg, fill = Temp_variability_trt), shape = 21) +
  scale_fill_manual(values = c('grey',color_3H, color_3L), name = 'Treatment') +
  scale_color_manual(values = c(color_3H, color_3L), name = 'Treatment', guide = "none") +
  ylab('Periphyton (mg)') +
  xlab('Days in microcosm') + xlim(0,45) +
  facet_wrap(~NaCl,
             labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  theme_bw(base_size = 9); p.periphyton

################ Mass through time ################
# Individual tadpole mass comes from lc.mass directly 
mass.dat = lc.mass |>
  filter(Temp_variability_trt %in% c('High','Low'))

mass.medians = mass.dat |>
  group_by(Temp_variability_trt, NaCl, day_since_start) |>
  summarise(mass_g = median(mass_g, na.rm = T))

p.mass = ggplot(mass.dat) +
  geom_path(data = mass.medians, 
            aes(x = day_since_start, y = mass_g,
                col = Temp_variability_trt), linetype = 2) +
  geom_boxplot(aes(x = day_since_start, y = mass_g, 
                   fill = Temp_variability_trt,
                   group = interaction(day_since_start, Temp_variability_trt)),
               linewidth = 0.3) +
  geom_point(aes(x = day_since_start,
                 y = mass_g, fill = Temp_variability_trt), shape = 21) +
  scale_fill_manual(values = c(color_3H, color_3L)) +
  scale_color_manual(values = c(color_3H, color_3L)) +
  ylab('Mass (g)') +
  xlab('Days in microcosm') + xlim(0,45) +
  facet_wrap(~NaCl,
             labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  theme_bw(base_size = 9); p.mass

################ Join plots ################
top = plot_grid(
  p.tadpole + facet_theme_nice + theme(axis.title.x = element_blank(), legend.position = 'none'),
  p.mass + facet_theme_nice + theme(axis.title.x = element_blank(), legend.position = 'none'),
  
  p.periphyton + facet_theme_nice + theme(axis.title.x = element_blank(), legend.key.width = unit(0.3,'cm')),
  p.chl + facet_theme_nice + theme(legend.position = 'none'),
  ncol = 1,
  labels = c("(a)","(b)", "(c)","(d)"),
  label_size = 8,
  # label_x = -0.01,   # shift labels left
  align = 'v'
)

plot_grid(
  top,
  p.sem + theme(plot.margin = margin(t = -5, r = 5, b = -5, l = -5)),
  ncol = 1,
  labels = c("", "(e)"),
  rel_heights = c(4,1.2),
  label_size = 8
)

ggsave('figures/Fig3_littlechillaz.png', width = 5.5, height = 7, dpi = 500,
       bg = 'white')
