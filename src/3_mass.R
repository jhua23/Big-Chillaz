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

ggplot(ttd.clean |> filter(TTD_Trt == 'NaCl')) +
  # Points
  geom_point(aes(x = sdtemp, y = Mass_mg, fill = meantemp), shape = 21, stroke = 0.2) +
  geom_text(data = mass.join.labels, 
            aes(x = sdtemp, y = Mass_mg+1, label = Temp_Trt, color = meantemp), size = 2) +
  scale_fill_gradientn(colours = c("#fcbba1", "#fc9272", "#fb6a4a", "#de2d26", "#a50f15","#421401"), 
                       name = 'Mean Temp') +
  scale_color_gradientn(colours = c("#fcbba1", "#fc9272", "#fb6a4a", "#de2d26", "#a50f15","#421401"), 
                        name = 'Mean Temp') +
  ylab('SD Temperature (°C)') + ylab('Mass (mg)') +
  facet_wrap(~TTD_Temp_Trt, ncol = 1,
             labeller = label_bquote(Temp == .(TTD_Temp_Trt) * degree * C)) +
  theme_bw(base_size = 9)

ggsave('figures/Fig3_mass_SD.png', width = 6.5, height = 4, dpi = 500)

