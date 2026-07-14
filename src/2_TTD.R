library(tidyverse)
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

# Treatment medians, used only for the descriptive plot layers below
ttd.medians = ttd.clean |> filter(TTD_Trt == 'NaCl') |>
  group_by(Temp_Trt, TTD_Temp_Trt, sdtemp, meantemp) %>%
  summarise(TTD_0.75 = quantile(TTD_Hr, 0.75, na.rm = T),
            TTD_0.25 = quantile(TTD_Hr, 0.25, na.rm = T),
            TTD_Hr = median(TTD_Hr, na.rm = T))

# Mixed-effects model on individual TTD_Hr values. 
# A random intercept for Temp_Trt accounts for the paired
# design and lets every treatment be weighted by its
# actual number of measured tadpoles (n = 11-17 per cell)

ttd_dat <- ttd.clean |>
  filter(TTD_Trt == 'NaCl') |>
  mutate(TTD_Temp_Trt = factor(TTD_Temp_Trt))

ttd_mod <- lmerTest::lmer(
  TTD_Hr ~ sdtemp * TTD_Temp_Trt + meantemp * TTD_Temp_Trt + (1 | Temp_Trt),
  data = ttd_dat
)

ttd_mod_df <- broom.mixed::tidy(ttd_mod, effects = 'fixed')
ttd_mod_df

# Simple slope of sdtemp within the 20C group -- refit with 20C as the
# reference level so its p-value can be read off directly, the same way the
# 11C slope is already reported above as the plain "sdtemp" main effect.
ttd_mod_20ref <- update(
  ttd_mod,
  data = ttd_dat |> mutate(TTD_Temp_Trt = relevel(TTD_Temp_Trt, ref = '20'))
)

ttd_slopes <- bind_rows(
  ttd_mod_df |> filter(term == 'sdtemp') |> mutate(TTD_Temp_Trt = 11),
  broom.mixed::tidy(ttd_mod_20ref, effects = 'fixed') |>
    filter(term == 'sdtemp') |> mutate(TTD_Temp_Trt = 20)
)

sig_ttd <- ttd_slopes |> filter(p.value < 0.05)

# Population-level fitted line from ttd_mod itself (fixed effects only, no
# random-effect/Temp_Trt adjustment), evaluated across the observed range of
# sdtemp in each significant facet with meantemp held at that facet's mean --
# rather than an independent lm() refit through the medians.
ttd_pred_grid <- ttd_dat |>
  filter(as.character(TTD_Temp_Trt) %in% as.character(sig_ttd$TTD_Temp_Trt)) |>
  group_by(TTD_Temp_Trt) |>
  reframe(sdtemp = seq(min(sdtemp), max(sdtemp), length.out = 100),
          meantemp = mean(meantemp))

ttd_X <- model.matrix(~ sdtemp * TTD_Temp_Trt + meantemp * TTD_Temp_Trt,
                       data = ttd_pred_grid)
ttd_V <- as.matrix(vcov(ttd_mod))[colnames(ttd_X), colnames(ttd_X)]
ttd_fit <- as.vector(ttd_X %*% lme4::fixef(ttd_mod)[colnames(ttd_X)])
ttd_se  <- sqrt(diag(ttd_X %*% ttd_V %*% t(ttd_X)))

ttd_pred <- ttd_pred_grid |>
  mutate(TTD_Hr = ttd_fit,
         lwr = ttd_fit - 1.96 * ttd_se,
         upr = ttd_fit + 1.96 * ttd_se,
         TTD_Temp_Trt = as.numeric(as.character(TTD_Temp_Trt)))

p.ttd = ggplot(ttd.clean |> filter(TTD_Trt == 'NaCl')) +
  geom_ribbon(data = ttd_pred, aes(x = sdtemp, ymin = lwr, ymax = upr),
              fill = 'grey60', alpha = 0.3) +
  geom_line(data = ttd_pred, aes(x = sdtemp, y = TTD_Hr),
            color = 'black', linetype = 2, linewidth = 0.3) +
  geom_jitter(aes(x = sdtemp, y = TTD_Hr, fill = meantemp), width = 0.05, # all points 
              size = 0.8, shape = 21, alpha = 0.7, stroke = 0.2) +
  geom_segment(data = ttd.medians, aes(x = sdtemp, xend = sdtemp, y = TTD_0.25, yend = TTD_0.75), color = 'black') + # 25th to 75th percentile
  geom_point(data = ttd.medians, aes(x = sdtemp, y = TTD_Hr, fill = meantemp), # median 
              size = 2, shape = 22, stroke = 0.2) +
  facet_wrap(~TTD_Temp_Trt, nrow = 1,
             labeller = label_bquote(Temp == .(TTD_Temp_Trt) * degree * C)) +
  scale_fill_gradientn(colours = color("smoothrainbow")(20)[8:20]) +
  scale_color_gradientn(colours = color("smoothrainbow")(20)[8:20]) +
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


