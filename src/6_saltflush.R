sf = read_csv('Data/Big ChillazOG_SaltFlush.csv') |> 
  mutate(death = if_else(Status == 1, Dead_Day, as.Date('2026-05-05'))) |> 
  left_join(trt_rate)

#################### Feeding Events ###############
sf_long <- sf %>%
  pivot_longer(
    cols = matches("^2026"),
    names_to = "date",
    values_to = "feeding_event") %>%
  mutate(date = as.Date(date)) %>%
  filter(feeding_event == 1) %>%
  group_by(NaCl, Temp_Trt) %>%
  mutate(day = as.numeric(date - min(date, na.rm = TRUE))) %>%
  ungroup()

sf_food = sf_long |> 
  group_by(NaCl, Temp_Trt) |> 
  summarise(food = n()) |> 
  left_join(trt_rate)
  
p.food = ggplot(sf_food) +
  geom_col(aes(x = Temp_Trt, y = food, fill = sdtemp), col = 'black', linewidth = 0.2) +
  scale_fill_gradientn(colours = color("sunset")(20),name = 'SD Temp (°C)') +
  xlab('Treatment') +
  ylab('Feeding Event') +
  facet_wrap(~NaCl,
             labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  facet_theme_nice

#################### Mortality ###############
sf.dead = sf |> 
  group_by(NaCl, Temp_Trt, sdtemp) |> 
  mutate(tot = n()) |> 
  filter(Status == 1) |>
  group_by(NaCl, Temp_Trt, sdtemp, tot) |> 
  summarise(mortality = n()) |> 
  mutate(perMortality = 100*mortality/tot)

p.dead = ggplot(sf.dead) +
  geom_col(aes(x = Temp_Trt, y = perMortality, fill = sdtemp), col = 'black', linewidth = 0.2) +
  scale_fill_gradientn(colours = color("sunset")(20),name = 'SD Temp (°C)') +
  xlab('Treatment') +
  ylab('Mortality (%)') +
  facet_wrap(~NaCl,
             labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  facet_theme_nice

#################### Mass ###############
p.mass = ggplot(sf) +
  geom_boxplot(aes(x = Temp_Trt, y = Mass_g, fill = sdtemp), linewidth = 0.3, outlier.size = 0.3) +
  xlab('Temp Treatment') +
  ylab('Mass (g)') +
  scale_fill_gradientn(colours = color("sunset")(20),name = 'SD Temp (°C)') +
  facet_wrap(~NaCl,
             labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  facet_theme_nice; p.mass

#################### Stage ###############
p.stage = ggplot(sf) +
  geom_boxplot(aes(x = Temp_Trt, y = Stage, fill = sdtemp), linewidth = 0.3, outlier.size = 0.3) +
  xlab('Temp Treatment') +
  ylab('Stage') +
  scale_fill_gradientn(colours = color("sunset")(20),name = 'SD Temp (°C)') +
  facet_wrap(~NaCl,
             labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  facet_theme_nice; p.stage

################ Join plots ################
plot_grid(
  p.food + theme(axis.title.x = element_blank(), legend.position = 'none'),
  p.dead + theme(axis.title.x = element_blank(), legend.key.width = unit(0.3,'cm'),
                 legend.key.height = unit(0.3,'cm')),
  p.mass + theme(axis.title.x = element_blank(), legend.position = 'none'),
  p.stage + theme(legend.position = 'none'),
  ncol = 1,
  labels = c("(a)","(b)", "(c)", "(d)"),
  label_size = 8,
  align = 'v'
)


ggsave('figures/Fig4_saltflush.png', width = 6.5, height = 5, dpi = 500)

