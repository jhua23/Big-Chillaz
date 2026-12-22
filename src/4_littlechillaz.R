library(tidyverse)
library(cowplot)
source('src/functions/facet_theme_nice.R')

########################### Load little chillaz mass data ###########################
lc.mass = read_csv('Data/lilchillaz_mass_take downs.csv') |> 
  rename(Bucket_location = bucket, date_mass = date) |> 
  mutate(Bucket_location = as.numeric(Bucket_location)) |> 
  mutate(mass_g = if_else(mass_g > 0.25, mass_g/10, mass_g))

color_3H = "#521A13"
color_3L =  "#e0695a" 

color_3L = "#ebd323"
color_3H =  "#b0760b"

# Grayscale / colour-blind accessibility: treatments are also distinguished
# by point shape and line type, not colour alone.
trt_shapes = c(Background = 22, High = 21, Low = 24)
trt_linetypes = c(Background = "dotted", High = "solid", Low = "dashed")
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
  geom_smooth(aes(x = day_since_start, y = Chl_ug.l, col = Temp_variability_trt,
                  group = Temp_variability_trt, linetype = Temp_variability_trt),
              alpha = 0.2, linewidth = 0.4) +
  geom_smooth(aes(x = day_since_start, y = Chl_ug.l, col = Temp_variability_trt,
                  group = Temp_variability_trt, linetype = Temp_variability_trt),
              se = FALSE, linewidth = 0.4) +
  
  geom_jitter(aes(x = day_since_start, y = Chl_ug.l, fill = Temp_variability_trt,
                  shape = Temp_variability_trt),
             size = 0.8, stroke = 0.1) +

  scale_shape_manual(values = trt_shapes, name = 'Treatment') +
  scale_linetype_manual(values = trt_linetypes, name = 'Treatment') +
  scale_color_manual(values = c('grey',color_3H, color_3L), 'Treatment') +
  scale_fill_manual(values = c('grey',color_3H, color_3L), 'Treatment') +
  ylab('Chl-a (µg/L)') +
  xlab('Day in Microcosm') + xlim(0,45) +
  # facet_wrap(~NaCl,
  #            labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  facet_wrap(~NaCl,
             labeller = label_bquote(Cl == .(NaCl * 0.607) ~ g~L^{-1})) +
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
                col = Temp_variability_trt, linetype = Temp_variability_trt)) +
  # geom_path(aes(x = day_since_start, y = ending_density, col = as.factor(NaCl), group = Bucket_location)) +
  geom_boxplot(aes(x = day_since_start,
                   y = 100*ending_density/8, fill = Temp_variability_trt, 
                   group = interaction(day_since_start, Temp_variability_trt)),
               position = "identity", linewidth = 0.3, outlier.colour = 'white', alpha = 0.8) +
  geom_point(aes(x = day_since_start,
                 y = 100*ending_density/8, fill = Temp_variability_trt,
                 shape = Temp_variability_trt), size = 0.8, stroke = 0.1) +
  scale_shape_manual(values = trt_shapes, name = 'Treatment') +
  scale_linetype_manual(values = trt_linetypes, name = 'Treatment') +
  scale_fill_manual(values = c(color_3H, color_3L), name = 'Treatment') +
  scale_color_manual(values = c(color_3H, color_3L), name = 'Treatment') +
  ylab('Tadpoles Alive (%)') +
  xlab('Day in Microcosm') + xlim(0,45) +
  # facet_wrap(~NaCl,
  #            labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  facet_wrap(~NaCl,
             labeller = label_bquote(Cl == .(NaCl * 0.607) ~ g~L^{-1})) +
  theme_bw(base_size = 9); p.tadpole


################ Periphyton growth through time ################
periphyton.mass = lc |> filter(!is.na(periphyton_mass_mg)) |> 
  # bind_rows(lc |>
  #             distinct(Bucket_location, Temp_variability_trt, NaCl) |>
  #             mutate(day_since_start = 0,
  #                    periphyton_mass_mg = 0)) |>
  arrange(Bucket_location, day_since_start) 

periphyton.mass.median = periphyton.mass |> 
  group_by(Temp_variability_trt, NaCl, day_since_start) |> 
  summarise(periphyton_mass_mg = median(periphyton_mass_mg)) |> 
  filter(Temp_variability_trt != 'Background')

p.periphyton = periphyton.mass |> 
  ggplot() +
  geom_path(data = periphyton.mass.median, 
            aes(x = day_since_start, y = periphyton_mass_mg,
                col = Temp_variability_trt, linetype = Temp_variability_trt)) +
  geom_boxplot(aes(x = day_since_start,
                   y = periphyton_mass_mg, fill = Temp_variability_trt, 
                   group = interaction(day_since_start, Temp_variability_trt)),
                  position = "identity", linewidth = 0.3, alpha = 0.8, outlier.colour = 'white') +
  geom_point(aes(x = day_since_start,
                 y = periphyton_mass_mg, fill = Temp_variability_trt,
                 shape = Temp_variability_trt), stroke = 0.1, size = 0.8) +
  scale_shape_manual(values = trt_shapes, name = 'Treatment') +
  scale_linetype_manual(values = trt_linetypes, name = 'Treatment', guide = "none") +
  scale_fill_manual(values = c('grey',color_3H, color_3L), name = 'Treatment') +
  scale_color_manual(values = c(color_3H, color_3L), name = 'Treatment', guide = "none") +
  ylab('Periphyton (mg)') +
  xlab('Day in Microcosm') + xlim(0,45) +
  # facet_wrap(~NaCl,
  #            labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  facet_wrap(~NaCl,
             labeller = label_bquote(Cl == .(NaCl * 0.607) ~ g~L^{-1})) +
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
            aes(x = day_since_start, y = mass_g*1000,
                col = Temp_variability_trt, linetype = Temp_variability_trt)) +
  geom_boxplot(aes(x = day_since_start, y = mass_g*1000, 
                   fill = Temp_variability_trt,
                   group = interaction(day_since_start, Temp_variability_trt)),
               linewidth = 0.3, alpha = 0.8, outlier.colour = 'white') +
  geom_jitter(aes(x = day_since_start,
                 y = mass_g*1000, fill = Temp_variability_trt,
                 shape = Temp_variability_trt), size = 0.8, stroke = 0.1) +
  scale_shape_manual(values = trt_shapes) +
  scale_linetype_manual(values = trt_linetypes) +
  scale_fill_manual(values = c(color_3H, color_3L)) +
  scale_color_manual(values = c(color_3H, color_3L)) +
  ylab('Mass (mg)') +
  xlab('Day in Microcosm') + xlim(0,45) +
  # facet_wrap(~NaCl,
  #            labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  facet_wrap(~NaCl,
             labeller = label_bquote(Cl == .(NaCl * 0.607) ~ g~L^{-1})) +
  theme_bw(base_size = 9); p.mass

################ Join plots ################
plot_grid(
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

# Check color blind and grayscale 
library(khroma)
cols <- c(background = 'grey',   # SEM paths
          High = "#b0760b", Low = "#ebd323")  # Fig 4 treatments
plot_scheme_colourblind(cols)

ggsave('figures/Fig4_littlechillaz.png', width = 5.5, height = 5.5, dpi = 500,
       bg = 'white')

################ Statistics: effect of NaCl and NaCl x Temp variability ################

# Survival: one count per bucket (out of 8 starting tadpoles) at the
# destructive-sampling date -- a binomial GLM, same approach as the egg
# mortality analysis (5_eggMortality.r). day_since_start is included since
# buckets were destructively sampled at different timepoints.
survival.dat = lc |>
  filter(Temp_variability_trt %in% c('High','Low')) |>
  filter(destructive_sample == 1) |>
  filter(!is.na(ending_density)) |>
  mutate(died = 8 - ending_density)

survival_mod <- glm(
  cbind(ending_density, died) ~ Temp_variability_trt * factor(NaCl) + day_since_start,
  data = survival.dat, family = binomial
)
broom::tidy(survival_mod, exponentiate = TRUE, conf.int = TRUE)

# Mass: multiple individually weighed tadpoles per bucket, so a random
# intercept for Bucket_location accounts for that clustering (matches
# mass_mod in 2_mass.R). day_since_start controls for buckets being
# destructively sampled at different timepoints.
mass_mod_lc <- lmerTest::lmer(
  mass_g*1000 ~ Temp_variability_trt * factor(NaCl) + day_since_start + (1 | Bucket_location),
  data = mass.dat
)
broom.mixed::tidy(mass_mod_lc, effects = 'fixed')

# Mass, expressed as a % difference: same data/random-effect structure as
# mass_mod_lc, but fit on log(mass_g) so the Temp_variability_trt
# coefficient converts directly into a percent difference, and without the
# NaCl interaction (not significant for mass -- see mass_mod_lc above), so
# there's a single clean overall High-vs-Low effect size to report.
mass_mod_log <- lmerTest::lmer(
  log(mass_g) ~ Temp_variability_trt + factor(NaCl) + day_since_start + (1 | Bucket_location),
  data = mass.dat
)
broom.mixed::tidy(mass_mod_log, effects = 'fixed', conf.int = TRUE)

mass_pct_larger <- (1 / exp(lme4::fixef(mass_mod_log)['Temp_variability_trtLow']) - 1) * 100
mass_pct_larger_ci <- (1 / exp(rev(confint(mass_mod_log, parm = 'Temp_variability_trtLow', method = 'Wald'))) - 1) * 100
mass_pct_larger; mass_pct_larger_ci

# Periphyton: unlike mass and chlorophyll, periphyton is (nearly) a single
# measurement per bucket (median 1 row/bucket, max 2) -- there isn't
# enough real within-bucket replication to justify a random effect, so a
# plain linear model is used instead of a mixed model.
periphyton_mod <- lm(
  periphyton_mass_mg ~ Temp_variability_trt * factor(NaCl) + day_since_start,
  data = lc |> filter(Temp_variability_trt %in% c('High','Low'), !is.na(periphyton_mass_mg))
)
broom::tidy(periphyton_mod)

periphyton_mod <- lm(
  periphyton_mass_mg ~ Temp_variability_trt * factor(NaCl) + day_since_start,
  data = lc |> filter(!is.na(periphyton_mass_mg))
)
broom::tidy(periphyton_mod)[-1,]

# Chlorophyll-a: repeated water-column measurements per bucket over time
# (median 6 samples/bucket, up to 7) -- a random intercept for
# Bucket_location accounts for that repeated-measures structure.
chl_mod <- lmerTest::lmer(
  Chl_ug.l ~ Temp_variability_trt * factor(NaCl) + day_since_start + (1 | Bucket_location),
  data = lc |> filter(Temp_variability_trt %in% c('High','Low'), !is.na(Chl_ug.l))
)
broom.mixed::tidy(chl_mod, effects = 'fixed')
