library(tidyverse)
library(purrr)
library(broom)

table(ttd.clean$TTD_Trt, useNA = 'always')

ggplot(ttd.clean) +
  geom_boxplot(aes(x = Temp_Trt, y = Mass_mg, fill = TTD_Trt)) +
  facet_wrap(~TTD_Temp_Trt)

mass.join.labels = ttd.clean |>
  filter(TTD_Trt == 'NaCl') |>
  group_by(Temp_Trt, TTD_Temp_Trt) |>
  summarise(Mass_mg = max(Mass_mg, na.rm = T),
            sdtemp = max(sdtemp, na.rm = T),
            meantemp = max(meantemp, na.rm = T))

# Treatment medians, used only for the descriptive plot layers below
ttd.mass.medians = ttd.clean |>
  filter(TTD_Trt == 'NaCl') |>
  group_by(TTD_Temp_Trt, sdtemp, meantemp) |>
  summarise(Mass_0.75 = quantile(Mass_mg, 0.75, na.rm = T),
            Mass_0.25 = quantile(Mass_mg, 0.25, na.rm = T),
            Mass_mg = median(Mass_mg, na.rm = T)) |>
  ungroup()

# Mixed-effects model on individual Mass_mg values (not pre-aggregated to
# treatment medians). A random intercept for Temp_Trt accounts for the
# clustering of individuals within the 17 rearing treatments, since sdtemp
# and meantemp are treatment-level covariates -- matches ttd_mod (2_TTD.R)
# and hazard_trt_mod (2_hazard.R).
mass_dat <- ttd.clean |>
  filter(TTD_Trt == 'NaCl') |>
  mutate(TTD_Temp_Trt = factor(TTD_Temp_Trt))

# Test meantemp first, before committing to a model structure: fit with
# meantemp * TTD_Temp_Trt included and check whether either meantemp term
# reaches significance.
mass_mod_full <- lmerTest::lmer(
  Mass_mg ~ sdtemp * TTD_Temp_Trt + meantemp * TTD_Temp_Trt + (1 | Temp_Trt),
  data = mass_dat
)
broom.mixed::tidy(mass_mod_full, effects = 'fixed')
# Unlike ttd_mod/hazard_trt_mod, meantemp IS significant here (p = 0.0002
# main effect, p = 0.023 interaction) -- keep it, rather than simplifying
# to sdtemp only.
mass_mod <- mass_mod_full

mass_mod_df <- broom.mixed::tidy(mass_mod, effects = 'fixed')
mass_mod_df

# Simple slopes within the 20C group -- refit with 20C as the reference
# level so their p-values can be read off directly, the same way the 11C
# slopes are already reported above as the plain "sdtemp"/"meantemp" main
# effects (matches ttd_mod_20ref / hazard_trt_mod_20ref).
mass_mod_20ref <- update(
  mass_mod,
  data = mass_dat |> mutate(TTD_Temp_Trt = relevel(TTD_Temp_Trt, ref = '20'))
)

mass_slopes <- bind_rows(
  mass_mod_df |> filter(term == 'sdtemp') |> mutate(TTD_Temp_Trt = 11),
  broom.mixed::tidy(mass_mod_20ref, effects = 'fixed') |>
    filter(term == 'sdtemp') |> mutate(TTD_Temp_Trt = 20)
)
mass_slopes

sig_mass <- mass_slopes |> filter(p.value < 0.05)

# Population-level fitted line from mass_mod itself (fixed effects only,
# no random-effect/Temp_Trt adjustment), evaluated across the observed
# range of sdtemp in each significant facet with meantemp held at that
# facet's mean -- rather than an independent lm() refit through the
# medians.
mass_pred_grid <- mass_dat |>
  filter(as.character(TTD_Temp_Trt) %in% as.character(sig_mass$TTD_Temp_Trt)) |>
  group_by(TTD_Temp_Trt) |>
  reframe(sdtemp = seq(min(sdtemp), max(sdtemp), length.out = 100),
          meantemp = mean(meantemp))

mass_X <- model.matrix(~ sdtemp * TTD_Temp_Trt + meantemp * TTD_Temp_Trt,
                        data = mass_pred_grid)
mass_V <- as.matrix(vcov(mass_mod))[colnames(mass_X), colnames(mass_X)]
mass_fit <- as.vector(mass_X %*% lme4::fixef(mass_mod)[colnames(mass_X)])
mass_se  <- sqrt(diag(mass_X %*% mass_V %*% t(mass_X)))

mass_pred <- mass_pred_grid |>
  mutate(Mass_mg = mass_fit,
         lwr = mass_fit - 1.96 * mass_se,
         upr = mass_fit + 1.96 * mass_se,
         TTD_Temp_Trt = as.numeric(as.character(TTD_Temp_Trt)))

p.mass = ggplot(ttd.clean |> filter(TTD_Trt == 'NaCl')) +
  geom_ribbon(data = mass_pred, aes(x = sdtemp, ymin = lwr, ymax = upr),
              fill = 'grey60', alpha = 0.3) +
  geom_line(data = mass_pred, aes(x = sdtemp, y = Mass_mg),
            color = 'black', linetype = 2, linewidth = 0.3) +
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
