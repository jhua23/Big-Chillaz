source('src/SEM_Analysis.R')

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
  left_join(lc.mass)
  
dup.buckets = lc |> group_by(Bucket_location) |> 
  filter(sum(destructive_sample) > 1) # what to do with bucket 28? 
destruction = lc |> 
  filter(destructive_sample == 1) 
destruction |> 
  count(date, Temp_variability_trt)
destruction |> 
  count(Temp_variability_trt)

# Methods say 145 buckets, dataset has 72 bucket IDs. 
# Bucket 2, 39, 45, 51 two destructive sampling events? All "background" buckets
# Bucket 28, only two time points, both destructive?
# Bucket 35, 124, 134, duplicate date 
# Bucket 56, only one time point? 
# Bucket 31, date says 2025-04-30, but days since start is 42
# Bucket 39 date says 2015 not 2025
# Bucket 131 missing days since start for destruction date 
# In low treatments, sometimes days since start for 2025-05-15 = 28 sometimes = 27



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
  ylab('Chlorophyll-a (µg/L)') +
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
  ylab('Tadpoles remaining (%)') +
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
  ylab('Periphyton mass (mg)') +
  xlab('Days in microcosm') + xlim(0,45) +
  facet_wrap(~NaCl,
             labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  theme_bw(base_size = 9); p.periphyton

################ Mass through time ################
mass.medians = lc |> 
  filter(destructive_sample == 1) |> 
  filter(Temp_variability_trt %in% c('High','Low')) |> 
  group_by(Temp_variability_trt, NaCl, day_since_start) |> 
  summarise(mass_g = median(mass_g, na.rm = T))

p.mass = ggplot(lc |> filter(Temp_variability_trt %in% c('High','Low'))) +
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
facet_theme_nice <- 
  theme(strip.background = element_rect(fill = "grey92", color = NA),
        strip.text = element_text(size = 8, face = "bold",  margin = margin(t = 1, b = 1)),
        panel.spacing = unit(1, "lines"),
        panel.border = element_rect(color = "grey70", fill = NA, linewidth = 0.5),
        panel.grid.major = element_line(color = "grey92", linewidth = 0.3),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = "grey98", color = NA),
        plot.margin = margin(t = 5, r = 5, b = 5, l = 15))


# (p.tadpole + theme(legend.position = 'none', axis.title.x = element_blank())) / 
#   (p.periphyton + theme(axis.title.x = element_blank())) / 
#   (p.chl + theme(legend.position = 'none', axis.title.x = element_blank())) /
#   (p.mass + theme(legend.position = 'none')) +
#   plot_layout(guides = 'collect') & facet_theme_nice


top = plot_grid(
  p.tadpole + facet_theme_nice + theme(axis.title.x = element_blank(), legend.position = 'none'),
  p.periphyton + facet_theme_nice + theme(axis.title.x = element_blank(), legend.key.width = unit(0.3,'cm')),
  p.chl + facet_theme_nice + theme(axis.title.x = element_blank(), legend.position = 'none'),
  p.mass + facet_theme_nice + theme(legend.position = 'none'),
  ncol = 1,
  labels = c("(a)","(b)", "(c)","(d)"),
  label_size = 8,
  # label_x = -0.01,   # shift labels left
  align = 'v'
)

plot_grid(
  top,
  p.sem + theme(plot.margin = margin(t = -5, r = 5, b = 1, l = 15)),
  ncol = 1,
  labels = c("", "(e)"),
  rel_heights = c(4,1),
  label_size = 8
)

ggsave('figures/Fig3_littlechillaz_SD.png', width = 6.5, height = 7, dpi = 500,
       bg = 'white')

######################## other plots ########################
# lc |> 
#   ggplot() +
#   geom_point(aes(x = ending_density, y = Chl_ug.l, col = as.factor(NaCl))) +
#   scale_color_manual(values = c('lightblue4', 'gold3')) +
#   facet_wrap(~Temp_variability_trt)
# 
# lc |> 
#   ggplot() +
#   geom_point(aes(x = ending_density, y = periphyton_mass_mg, col = as.factor(NaCl))) +
#   scale_color_manual(values = c('lightblue4', 'gold3')) +
#   facet_wrap(~Temp_variability_trt)
# 
# lc |> 
#   ggplot() +
#   geom_point(aes(x = periphyton_mass_mg, y = Chl_ug.l, col = as.factor(NaCl))) +
#   scale_color_manual(values = c('lightblue4', 'gold3')) +
#   facet_wrap(~Temp_variability_trt)
# 
# ggplot(lc) +
#   geom_boxplot(aes(x = Temp_variability_trt, y = `tadpole _survival`, group = Temp_variability_trt)) +
#   facet_wrap(~NaCl)
# 
# ggplot(lc) +
#   geom_boxplot(aes(x = Temp_variability_trt, y = Chl_ug.l, group = Temp_variability_trt)) +
#   facet_wrap(~NaCl)
# 
# ggplot(lc) +
#   geom_boxplot(aes(x = Temp_variability_trt, y = periphyton_mass_mg, group = Temp_variability_trt)) +
#   facet_wrap(~NaCl)
# 
# 
