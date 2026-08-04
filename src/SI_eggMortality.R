library(broom)
library(tidyverse)
source('src/functions/renameTreatments.R')
usecols = c('#364B9A',"#4064A9","#CAE5E7", "#DE402E", "#C22029")

####################### Egg mortality #######################
egg = read_csv('Data/Egg_survival.csv') |> 
  rename(Temp_Trt = Trt) |> 
  left_join(trt_rate) |> # from 2_tempplots
  label_treatments()

p.egg = ggplot(egg) +
  geom_col(aes(x = Trt_Label, y = Perc_egg_mortality, fill = sdtemp)) +

  scale_fill_gradientn(colors = usecols, name = 'SD\nTemp (°C)') +
  xlab('Temperature Treatment') + 
  ylab('Percent Egg Mortality') +
  theme_bw(base_size = 9) +
  facet_theme_nice

# Does egg mortality depend on mean or SD temperature?
# Binomial GLM on counts (Egg_mortality out of Total_tadpoles), rather than
# an lm on the percentage, since these are proportion-of-count data.
egg_glm <- glm(cbind(Egg_mortality, Survived_G25) ~ meantemp + sdtemp,
               data = egg, family = binomial)
tidy(egg_glm)

####################### Mass of control tadpoles from Exp1 and Exp2 #######################
# Mixed-effects model on individual tadpole masses. A random intercept for Temp_Trt accounts for the paired
# design, so those two groups aren't independent. 
mass_mod <- lmerTest::lmer(
  Mass_mg ~ meantemp * factor(TTD_Temp_Trt) + sdtemp * factor(TTD_Temp_Trt) +
    (1 | Temp_Trt),
  data = ttd.clean |> filter(TTD_Trt == 'Control')
)

mass_mod_df <- broom.mixed::tidy(mass_mod, effects = 'fixed')
mass_mod_df

sig_df <- mass_mod_df %>%
  filter(str_detect(term, "sdtemp")) %>%
  filter(p.value < 0.05)

# Linear model with multiple regression include mean temp
ttd.mass.medians = ttd.clean |> 
  filter(TTD_Trt == 'Control') |> 
  group_by(TTD_Temp_Trt, sdtemp, meantemp) |> 
  summarise(Mass_0.75 = quantile(Mass_mg, 0.75, na.rm = T),
            Mass_0.25 = quantile(Mass_mg, 0.25, na.rm = T),
            Mass_mg = median(Mass_mg, na.rm = T)) |> 
  ungroup()


p.mass.control = ggplot(ttd.clean |> filter(TTD_Trt == 'Control')) +
  # Points
  geom_jitter(aes(x = sdtemp, y = Mass_mg, fill = meantemp), width = 0.05, # all points 
              size = 0.8, shape = 21, alpha = 0.7, stroke = 0.2) +
  geom_segment(data = ttd.mass.medians, aes(x = sdtemp, xend = sdtemp, y = Mass_0.25, yend = Mass_0.75), color = 'black') + # 25th to 75th percentile
  geom_point(data = ttd.mass.medians, aes(x = sdtemp, y = Mass_mg, fill = meantemp), # median 
             size = 2, shape = 22, stroke = 0.2) +
  scale_fill_gradientn(colours = color("smoothrainbow")(20)[8:20], name = 'Mean\nTemp (°C)') +
  scale_color_gradientn(colours = color("smoothrainbow")(20)[8:20]) +
  xlab('SD Temperature (°C)') + ylab('Mass (mg)') +
  facet_wrap(~TTD_Temp_Trt, ncol = 2,
             labeller = label_bquote(Temp == .(TTD_Temp_Trt) * degree * C)) +
  theme_bw(base_size = 9); p.mass.control

####################### Join Plots #######################
plot_grid(
  p.egg + facet_theme_nice + theme(legend.key.width = unit(0.3,'cm'), axis.text.x = element_text(size = 6)),
  p.mass.control + facet_theme_nice + theme(legend.key.width = unit(0.3,'cm')),
  ncol = 1,
  labels = c("(a)","(b)"),
  label_size = 8,
  align = 'v'
)

ggsave('figures/FigS_Egg_ControlMass.png', width = 6.5, height = 5, dpi = 500)

