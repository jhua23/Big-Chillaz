library(tidyverse)
library(MetBrewer)
library(patchwork)

# TempPulse_TTD.csv (numbers represent the pulse temp and A/B numbers represent the early vs late pulse temp)
# 5 = A4 and B4 (depending on early or late -- seen in exposure column)
# 8 = A8 and B8
# 12 = A12 and B12
# 18 = A18 and B18
# 24 = A24 and B24
# 
# Temp_Var_TTD.csv (letters refer to pools and numbers refer to the intended temperature standard deviation)
# A = 0
# B = 2
# C = 4
# D = 6
# E = 8
# F = 10

ttd.OG = read_csv('data/BigChillazOG_TTD.csv') 

ttd.remix = read_csv('data/BigChillazRemix_TTD.csv') 

ttd.clean = ttd.OG |> bind_rows(ttd.remix) |> 
  left_join(trt_rate) |> 
  mutate(Temp_Trt = factor(Temp_Trt, levels = c("A", "B", "C", "D", "E", "F",
                                                 "A5", "A8", "A12", "A18", "A24",
                                                 "B5", "B8", "B12", "B18", "B24", 
                                                 "X12")))
# Create a copy where facet labels are swapped
dat <- ttd.clean |> 
  filter(TTD_Trt == "NaCl")

other_dat <- dat |> 
  filter(TTD_Trt == "NaCl") |>
  mutate(TTD_Temp_Trt = case_when(
    TTD_Temp_Trt == unique(dat$TTD_Temp_Trt)[1] ~ unique(dat$TTD_Temp_Trt)[2],
    TTD_Temp_Trt == unique(dat$TTD_Temp_Trt)[2] ~ unique(dat$TTD_Temp_Trt)[1]))

ggplot(ttd.clean |> filter(TTD_Trt == 'NaCl')) +
  # Grey line = regression from the other facet
  geom_smooth(data = other_dat,
              aes(x = sdtemp, y = TTD_Hr, group = 1),
              method = "lm", se = FALSE, color = "grey60", linetype = 2, linewidth = 0.3) +
  # Black line = regression from current facet
  geom_smooth(aes(x = sdtemp, y = TTD_Hr), 
              method = "lm", se = FALSE, color = 'black', linewidth = 0.8) +
  scale_fill_met_c('Homer1', direction = -1) +
  geom_boxplot(aes(x = sdtemp, y = TTD_Hr, group = meantemp, color = meantemp), 
               outlier.colour = 'white') +
  geom_jitter(aes(x = sdtemp, y = TTD_Hr, color = meantemp), width = 0.1, 
              size = 0.8) +
  facet_wrap(~TTD_Temp_Trt,
             labeller = label_bquote(Temp == .(TTD_Temp_Trt) * degree * C)) +
  scale_colour_gradientn(colours = c("#fcbba1", "#fc9272", "#fb6a4a", "#de2d26", "#a50f15","#421401")) +
  ylab('TTD (hours)') + xlab('SD Temperature (°C)') +
  theme_bw(base_size = 9) +
  theme(strip.background = element_blank(),
        strip.text = element_text(color = "black", face = "plain"))

ggsave('figures/Fig2_TTDvsSD.png', width = 6.5, height = 2.5, dpi = 500)


# Groups are different? 
ttd.clean |> filter(TTD_Trt == 'NaCl') |> 
  ggplot() + 
  geom_boxplot(aes(x = as.factor(TTD_Temp_Trt), y = TTD_Hr))

ttd.clean |> filter(TTD_Trt != 'NaCl') |> 
  ggplot() + 
  geom_boxplot(aes(x = as.factor(TTD_Temp_Trt), y = TTD_Hr))


ttd.clean |> filter(TTD_Trt == 'NaCl') |> 
  ggplot() + 
  geom_boxplot(aes(x = as.factor(Temp_Trt), y = TTD_Hr, fill = sdtemp)) +
  facet_wrap(~TTD_Temp_Trt, nrow = 2)

ttd.clean  |> filter(TTD_Trt == 'NaCl') |> 
  ggplot() + 
  geom_boxplot(aes(x = as.factor(Temp_Trt), y = TTD_Hr, fill = Exposure)) +
  facet_wrap(~TTD_Temp_Trt, nrow = 2)

ttd.clean  |> filter(TTD_Trt == 'NaCl') |> 
  ggplot() + 
  geom_boxplot(aes(x = as.factor(Temp_Trt), y = TTD_Hr, fill = meantemp))

