library(tidyverse)
library(patchwork)
library(khroma)

source('src/1_tempplots.R')

# Load data
ttd.OG = read_csv('data/BigChillazOG_TTD.csv') |> mutate(study = 'OG')
ttd.remix = read_csv('data/BigChillazRemix_TTD.csv')  |> mutate(study = 'Remix')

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

# Linear model
ttd.medians = ttd.clean |> filter(TTD_Trt == 'NaCl') |> 
  group_by(Temp_Trt, TTD_Temp_Trt, sdtemp, meantemp) %>%
  summarise(TTD_0.75 = quantile(TTD_Hr, 0.75, na.rm = T),
            TTD_0.25 = quantile(TTD_Hr, 0.25, na.rm = T),
            TTD_Hr = median(TTD_Hr, na.rm = T))

lm_df <- ttd.medians %>% 
  group_by(TTD_Temp_Trt) %>% 
  group_modify(~{
    model <- lm(TTD_Hr ~ sdtemp, data = .x)
    bind_cols(
      broom::tidy(model),
      broom::glance(model) %>% select(r.squared))}) %>% 
  ungroup()

sig_df <- lm_df %>%
  filter(term == "sdtemp") %>%
  filter(p.value < 0.05)

p.ttd = ggplot(ttd.clean |> filter(TTD_Trt == 'NaCl')) +
  geom_smooth(data = subset(ttd.medians, TTD_Temp_Trt %in% sig_df$TTD_Temp_Trt), 
              aes(x = sdtemp, y = TTD_Hr), method = 'lm', color = 'black', linetype = 2, linewidth = 0.3) +
  scale_fill_met_c('Homer1', direction = -1) +
  geom_jitter(aes(x = sdtemp, y = TTD_Hr, fill = meantemp), width = 0.05, # all points 
              size = 0.8, shape = 21, alpha = 0.7, stroke = 0.2) +
  geom_segment(data = ttd.medians, aes(x = sdtemp, xend = sdtemp, y = TTD_0.25, yend = TTD_0.75), color = 'black') + # 25th to 75th percentile
  geom_point(data = ttd.medians, aes(x = sdtemp, y = TTD_Hr, fill = meantemp), # median 
              size = 2, shape = 22, stroke = 0.2) +
  facet_wrap(~TTD_Temp_Trt, nrow = 1,
             labeller = label_bquote(Temp == .(TTD_Temp_Trt) * degree * C)) +
  scale_fill_gradientn(colours = color("smoothrainbow")(20)[8:20]) +
  scale_color_gradientn(colours = color("smoothrainbow")(20)[8:20]) +
  # scale_colour_gradientn(colours = c("#fcbba1", "#fc9272", "#fb6a4a", "#de2d26", "#a50f15","#421401")) +
  ylab('TTD (hours)') + xlab('SD Temperature (°C)') +
  theme_bw(base_size = 9); p.ttd

ggsave(plot = p.ttd, 'figures/FigX_TTDvsSD.png', width = 6.5, height = 2.5, dpi = 500)

########################### statistics ###########################

# Do treatments differ in mean/median TTD
ttd.salt.11 = ttd.clean |> filter(TTD_Trt == 'NaCl', TTD_Temp_Trt == 11) 
ttd.salt.20 = ttd.clean |> filter(TTD_Trt == 'NaCl', TTD_Temp_Trt == 20) 

# ANOVA
summary(aov(TTD_Hr ~ Temp_Trt, data = ttd.salt.11))
summary(aov(TTD_Hr ~ Temp_Trt, data = ttd.salt.20))

# non parametric 
kruskal.test(TTD_Hr ~ Temp_Trt, data = ttd.salt.11)
kruskal.test(TTD_Hr ~ Temp_Trt, data = ttd.salt.20)

# Pairwise differences
pairwise.wilcox.test(ttd.salt.11$TTD_Hr, ttd.salt.11$Temp_Trt, p.adjust.method = "BH")
pairwise.wilcox.test(ttd.salt.20$TTD_Hr, ttd.salt.20$Temp_Trt, p.adjust.method = "BH")


res.20 <- pairwise.wilcox.test(ttd.salt.20$TTD_Hr, ttd.salt.20$Temp_Trt, p.adjust.method = "BH")
sig.20 <- as.data.frame(as.table(res.20$p.value)) %>%
  dplyr::filter(!is.na(Freq) & Freq < 0.05)

res.11 <- pairwise.wilcox.test(ttd.salt.11$TTD_Hr, ttd.salt.11$Temp_Trt, p.adjust.method = "BH")
sig.11 <- as.data.frame(as.table(res.11$p.value)) %>%
  dplyr::filter(!is.na(Freq) & Freq < 0.05)


