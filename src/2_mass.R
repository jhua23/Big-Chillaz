library(tidyverse)
library(purrr)
library(broom)

ttd.clean
table(ttd.clean$TTD_Trt, useNA = 'always')
table(ttd.clean$TTD_Trt, useNA = 'always')

ggplot(ttd.clean) +
  geom_boxplot(aes(x = Temp_Trt, y = Mass_mg, fill = TTD_Trt)) +
  facet_wrap(~TTD_Temp_Trt)

# Linear model
coef_df <- ttd.clean %>%
  group_by(TTD_Trt, TTD_Temp_Trt) %>%
  nest() %>%
  mutate(
    model = map(data, ~ lm(Mass_mg ~ sdtemp + meantemp, data = .x)),
    tidy = map(model, broom::tidy)
  ) %>%
  unnest(tidy) %>%
  mutate(p.05 = if_else(p.value < 0.05, TRUE, FALSE)) 

coef.sd = coef_df |> 
  filter(term == "sdtemp")


mass.join.labels = ttd.clean |> 
  filter(TTD_Trt == 'NaCl') |> 
  group_by(Temp_Trt, TTD_Temp_Trt) |> 
  summarise(Mass_mg = max(Mass_mg, na.rm = T), 
            sdtemp = max(sdtemp, na.rm = T), 
            meantemp = max(meantemp, na.rm = T))

# Linear model
lm_df <- ttd.clean |> filter(TTD_Trt == 'NaCl') |> 
  group_by(TTD_Temp_Trt, sdtemp) %>%
  summarise(Mass_mg = median(Mass_mg, na.rm = T)) |> 
  do(tidy(lm(Mass_mg ~ sdtemp, data = .))) %>%
  ungroup()

sig_df <- lm_df %>%
  filter(term == "sdtemp") %>%
  filter(p.value < 0.05)

# Linear model with multiple regression include mean temp
ttd.mass.medians = ttd.clean |> 
  filter(TTD_Trt == 'NaCl') |> 
  group_by(TTD_Temp_Trt, sdtemp, meantemp) |> 
  summarise(Mass_0.75 = quantile(Mass_mg, 0.75, na.rm = T),
            Mass_0.25 = quantile(Mass_mg, 0.25, na.rm = T),
            Mass_mg = median(Mass_mg, na.rm = T)) |> 
  ungroup()

lm_df <- ttd.mass.medians |> 
  group_by(TTD_Temp_Trt) |> 
  do(tidy(lm(Mass_mg ~ sdtemp, data = .))) %>%
  ungroup()

lm_df_multiple <- ttd.mass.medians |> 
  group_by(TTD_Temp_Trt) |> 
  do(tidy(lm(Mass_mg ~ sdtemp + meantemp, data = .))) %>%
  ungroup()

sig_df <- lm_df_multiple %>%
  filter(term == "sdtemp") %>%
  filter(p.value < 0.05)


p.mass = ggplot(ttd.clean |> filter(TTD_Trt == 'NaCl')) +
  # Points
  geom_jitter(aes(x = sdtemp, y = Mass_mg, fill = meantemp), width = 0.05, # all points 
              size = 0.8, shape = 21, alpha = 0.7, stroke = 0.2) +
  geom_segment(data = ttd.mass.medians, aes(x = sdtemp, xend = sdtemp, y = Mass_0.25, yend = Mass_0.75), color = 'black') + # 25th to 75th percentile
  geom_point(data = ttd.mass.medians, aes(x = sdtemp, y = Mass_mg, fill = meantemp), # median 
             size = 2, shape = 22, stroke = 0.2) +
  # geom_text(data = mass.join.labels, 
  #           aes(x = sdtemp, y = Mass_mg+1, label = Temp_Trt, color = meantemp), size = 2) +
  scale_fill_gradientn(colours = color("smoothrainbow")(20)[8:20], name = 'Mean\nTemp (°C)') +
  scale_color_gradientn(colours = color("smoothrainbow")(20)[8:20]) +
  xlab('SD Temperature (°C)') + ylab('Mass (mg)') +
  facet_wrap(~TTD_Temp_Trt, ncol = 2,
             labeller = label_bquote(Temp == .(TTD_Temp_Trt) * degree * C)) +
  theme_bw(base_size = 9); p.mass

ggsave(plot = p.mass, 'figures/FigX_mass_SD.png', width = 6.5, height = 4, dpi = 500)

########################### statistics ###########################

# Do treatments differ in mean/median mass
ttd.salt.11 = ttd.clean |> filter(TTD_Trt == 'NaCl', TTD_Temp_Trt == 11) 
ttd.salt.20 = ttd.clean |> filter(TTD_Trt == 'NaCl', TTD_Temp_Trt == 20) 

# ANOVA
summary(aov(Mass_mg ~ Temp_Trt, data = ttd.salt.11))
summary(aov(Mass_mg ~ Temp_Trt, data = ttd.salt.20))

# non parametric 
kruskal.test(Mass_mg ~ Temp_Trt, data = ttd.salt.11)
kruskal.test(Mass_mg ~ Temp_Trt, data = ttd.salt.20)

# Pairwise differences
pairwise.wilcox.test(ttd.salt.11$Mass_mg, ttd.salt.11$Temp_Trt, p.adjust.method = "BH")
pairwise.wilcox.test(ttd.salt.20$Mass_mg, ttd.salt.20$Temp_Trt, p.adjust.method = "BH")


res.20 <- pairwise.wilcox.test(ttd.salt.20$Mass_mg, ttd.salt.20$Temp_Trt, p.adjust.method = "BH")
sig.20 <- as.data.frame(as.table(res.20$p.value)) %>%
  dplyr::filter(!is.na(Freq) & Freq < 0.05)

res.11 <- pairwise.wilcox.test(ttd.salt.11$Mass_mg, ttd.salt.11$Temp_Trt, p.adjust.method = "BH")
sig.11 <- as.data.frame(as.table(res.11$p.value)) %>%
  dplyr::filter(!is.na(Freq) & Freq < 0.05)
