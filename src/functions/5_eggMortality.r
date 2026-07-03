library(broom)
usecols = c('#364B9A',"#4064A9","#CAE5E7", "#DE402E", "#C22029")

####################### Egg mortality #######################
egg = read_csv('Data/Egg_survival.csv') |> 
  rename(Temp_Trt = Trt) |> 
  left_join(trt_rate) |> 
  label_treatments()

p.egg = ggplot(egg) +
  geom_col(aes(x = Trt_Label, y = Perc_egg_mortality, fill = sdtemp)) +

  scale_fill_gradientn(colors = usecols, name = 'SD\nTemp (°C)') +
  xlab('Temperature Treatment') + 
  ylab('Percent Egg Mortality') +
  theme_bw(base_size = 9) +
  facet_theme_nice

####################### Mass of control tadpoles from Exp1 and Exp2 #######################
lm_df <- ttd.clean |> filter(TTD_Trt == 'Control') |> 
  group_by(TTD_Temp_Trt, sdtemp) %>%
  summarise(Mass_mg = median(Mass_mg, na.rm = T)) |> 
  do(tidy(lm(Mass_mg ~ sdtemp, data = .))) %>%
  ungroup()


# interaction?
ttd.clean |> filter(TTD_Trt == 'Control') |> 
  group_by(TTD_Temp_Trt, meantemp, sdtemp) %>%
  summarise(Mass_mg = median(Mass_mg, na.rm = T)) |> 
  ungroup() |> 
  group_by(TTD_Temp_Trt) |> 
  do(tidy(lm(Mass_mg ~ sdtemp + meantemp, data = .))) %>%
  ungroup()

# Don't group by temperature
ttd.clean |> filter(TTD_Trt == 'Control') |> 
  group_by(TTD_Temp_Trt, meantemp, sdtemp) %>%
  summarise(Mass_mg = median(Mass_mg, na.rm = T)) |> 
  ungroup() |> 
  do(tidy(lm(Mass_mg ~ meantemp + sdtemp + TTD_Temp_Trt, data = .))) %>%
  ungroup()


sig_df <- lm_df %>%
  filter(term == "sdtemp") %>%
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

