# Cox proportional-hazards analysis of the NaCl (salt) challenge.
#
# Control tadpoles are excluded from every model here: they almost never
# die (8/126 total, and zero at TTD_Temp_Trt = 11C specifically), so a
# Control-referenced hazard ratio is not identifiable at 11C and barely
# identifiable at 20C. Instead, Models compare hazard *between*
# rearing treatments among the NaCl-challenged tadpoles only -- i.e. how
# much more/less likely is a tadpole from one treatment to die, at any
# given time, than one from another treatment, given both were
# salt-challenged. NaCl tadpoles have a 97% event rate (479/495) in every
# treatment, so there's no separation problem here.
#
# Requires ttd.clean and trt_rate already in the environment (source
# src/2_TTD.R first, as with 2_mass.R/2_survival.R).
library(survival)
library(coxme)
library(coxphf)
library(broom)
library(tidyverse)
library(khroma)

mod.data <- ttd.clean |>
  filter(!is.na(TTD_Hr), !is.na(Status)) |>
  # Data correction: all 6 X12 Control replicates were recorded with
  # Status = 1 (death) despite TTD_Hr = 72 (the full observation window)
  # and normal Mass_mg / Gosner_Stage = 25 values -- confirmed miscoding
  # (these tadpoles reached Gosner 25 and were harvested, not killed).
  # Every other censored/surviving row in the dataset has Status = 0 at
  # TTD_Hr = 72; recoded here to match.
  mutate(Status = if_else(Temp_Trt == 'X12' & TTD_Trt == 'Control', 0, Status)) |>
  mutate(TTD_Temp_Trt = factor(TTD_Temp_Trt),
         TTD_Trt = factor(TTD_Trt, levels = c('Control', 'NaCl')))

# tidy() doesn't support coxme objects -- build estimate/CI/p by hand from
# the fixed effects and their (log-scale) covariance matrix.
tidy_coxme <- function(model, exponentiate = TRUE) {
  b <- fixef(model)
  se <- sqrt(diag(vcov(model)))
  out <- tibble(term = names(b), log_estimate = b, std.error = se,
                statistic = b / se, p.value = 2 * pnorm(-abs(b / se)),
                lwr = b - 1.96 * se, upr = b + 1.96 * se)
  if (exponentiate) out <- out |> mutate(across(c(log_estimate, lwr, upr), exp))
  out |> rename(estimate = log_estimate)
}

#################################################################
##### Diagnostic: Kaplan-Meier curves, NaCl vs Control      #####
#################################################################
km_fit <- survfit(Surv(TTD_Hr, Status) ~ TTD_Trt + TTD_Temp_Trt, data = mod.data)

km_df <- broom::tidy(km_fit) |>
  separate(strata, into = c('TTD_Trt', 'TTD_Temp_Trt'), sep = ', ') |>
  mutate(TTD_Trt = sub('TTD_Trt=', '', TTD_Trt),
         TTD_Temp_Trt = sub('TTD_Temp_Trt=', '', TTD_Temp_Trt))

p.km <- ggplot(km_df, aes(x = time, y = estimate, color = TTD_Trt)) +
  geom_step(linewidth = 0.8) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = TTD_Trt), alpha = 0.15, color = NA) +
  facet_wrap(~TTD_Temp_Trt, labeller = label_bquote(Temp == .(TTD_Temp_Trt) * degree * C)) +
  scale_color_manual(values = c(Control = '#364B9A', NaCl = '#DE402E')) +
  scale_fill_manual(values = c(Control = '#364B9A', NaCl = '#DE402E')) +
  xlab('Time (h)') + ylab('Survival probability') +
  theme_bw(base_size = 9)

# ggsave(plot = p.km, 'figures/FigX_HazardKM.png', width = 6.5, height = 3, dpi = 500)

#################################################################
##### NaCl-only data: Control tadpoles excluded from here on #####
#################################################################
# Reference treatment for every hazard ratio below: whichever treatment
# has the lowest observed sdtemp (A18, 2.72C), so "HR = 1.5"
# reads as "50% more hazard than the lowest SD treatment."
nacl_data <- mod.data |>
  filter(TTD_Trt == 'NaCl') |>
  mutate(Temp_Trt = droplevels(Temp_Trt))

ref_trt <- nacl_data |> ungroup() |> distinct(Temp_Trt, sdtemp) |>
  slice_min(sdtemp, n = 1) |> pull(Temp_Trt) |> as.character()
ref_trt

nacl_data <- nacl_data |> mutate(Temp_Trt = relevel(Temp_Trt, ref = ref_trt))

#################################################################
##### Model 2: hazard between rearing treatments (forest)   #####
#################################################################
# One coxph per TTD_Temp_Trt, comparing every treatment's hazard against
# ref_trt, among NaCl-challenged tadpoles only. No separation risk here
# (16-22 tadpoles per treatment, 97% event rate overall), so plain
# (non-Firth, non-frailty) coxph is fine -- each treatment is its own row,
# not repeated across TTD_Temp_Trt groups, so there's no paired/clustering
# structure to account for within this fit.
fit_temp_comparison <- function(df) {
  m <- coxph(Surv(TTD_Hr, Status) ~ Temp_Trt, data = df)
  broom::tidy(m, exponentiate = TRUE, conf.int = TRUE) |>
    transmute(Temp_Trt = sub('^Temp_Trt', '', term),
              HR = estimate, lwr = conf.low, upr = conf.high, p.value)
}

trt_hr <- bind_rows(
  fit_temp_comparison(nacl_data |> filter(TTD_Temp_Trt == '11')) |> mutate(TTD_Temp_Trt = '11'),
  fit_temp_comparison(nacl_data |> filter(TTD_Temp_Trt == '20')) |> mutate(TTD_Temp_Trt = '20')
) |>
  # add back the reference treatment at HR = 1 for each facet
  bind_rows(tibble(Temp_Trt = ref_trt, HR = 1, lwr = NA, upr = NA, p.value = NA,
                    TTD_Temp_Trt = c('11', '20'))) |>
  left_join(trt_rate) |>
  # numeric, not factor: label_bquote() substitutes a factor's internal
  # integer code (1, 2) rather than its label ("11", "20"), which produced
  # "Temp = 1C" / "Temp = 2C" facet titles when this was left as a factor.
  mutate(TTD_Temp_Trt = as.numeric(TTD_Temp_Trt))

p.forest <- ggplot(trt_hr, aes(x = fct_reorder(Temp_Trt, HR), y = HR)) +
  geom_pointrange(aes(ymin = lwr, ymax = upr), color = '#364B9A') +
  geom_hline(yintercept = 1, linetype = 2, linewidth = 0.3) +
  scale_y_log10() +
  ylab(paste0('Hazard Ratio (vs ', ref_trt, ', lowest SD temp)')) + xlab(NULL) +
  coord_flip() +
  facet_wrap(~TTD_Temp_Trt, labeller = label_bquote(Temp == .(TTD_Temp_Trt) * degree * C)) +
  theme_bw(base_size = 9)

# ggsave(plot = p.forest, 'figures/FigX_HazardForest.png', width = 7, height = 4.5, dpi = 500)

#################################################################
##### Model 3: does hazard scale with sdtemp?               #####
#################################################################
# A random intercept for Temp_Trt is still needed here even though
# Control is gone -- sdtemp is a Temp_Trt-level covariate (17 clusters),
# so this borrows the same logic as the mass/TTD_Hr mixed models earlier
# in the pipeline. This converges cleanly.

# Test meantemp first, before committing to a model structure: fit with
# meantemp * TTD_Temp_Trt included and check whether either meantemp term
# reaches significance.
hazard_trt_mod_full <- coxme(
  Surv(TTD_Hr, Status) ~ sdtemp * TTD_Temp_Trt + meantemp * TTD_Temp_Trt + (1 | Temp_Trt),
  data = nacl_data
)
tidy_coxme(hazard_trt_mod_full)
# meantemp (p = 0.96) and meantemp:TTD_Temp_Trt20 (p = 0.35) are both
# non-significant -- simplify to sdtemp only, matching ttd_mod in
# 2_TTD.R (which is tested the same way).
hazard_trt_mod <- coxme(
  Surv(TTD_Hr, Status) ~ sdtemp * TTD_Temp_Trt + (1 | Temp_Trt),
  data = nacl_data
)
hazard_trt_mod_df <- tidy_coxme(hazard_trt_mod)
hazard_trt_mod_df

# Simple sdtemp slope within the 20C group -- refit with 20C as the
# reference level so its p-value can be read off directly, the same way
# it's already reported above for the 11C reference group (matches the
# ttd_mod/ttd_mod_20ref pattern in 2_TTD.R).
hazard_trt_mod_20ref <- update(
  hazard_trt_mod,
  data = nacl_data |> mutate(TTD_Temp_Trt = relevel(TTD_Temp_Trt, ref = '20'))
)
hazard_trt_slopes <- bind_rows(
  hazard_trt_mod_df |> filter(term == 'sdtemp') |> mutate(TTD_Temp_Trt = 11),
  tidy_coxme(hazard_trt_mod_20ref) |> filter(term == 'sdtemp') |> mutate(TTD_Temp_Trt = 20)
)
hazard_trt_slopes

sig_trt <- hazard_trt_slopes |> filter(p.value < 0.05)

# Population-level fitted curve from hazard_trt_mod's fixed effects,
# evaluated across the observed sdtemp range in each significant facet
# only, anchored to ref_trt's own sdtemp -- the same reference point
# Model 2 uses -- so the two models land on the same scale.
trt_grid <- nacl_data |>
  filter(as.character(TTD_Temp_Trt) %in% as.character(sig_trt$TTD_Temp_Trt)) |>
  group_by(TTD_Temp_Trt) |>
  reframe(sdtemp = seq(min(sdtemp), max(sdtemp), length.out = 100)) |>
  arrange(TTD_Temp_Trt, sdtemp)

trt_X <- model.matrix(~ sdtemp * TTD_Temp_Trt, data = trt_grid)
trt_beta <- fixef(hazard_trt_mod)
trt_V <- vcov(hazard_trt_mod)[names(trt_beta), names(trt_beta)]
trt_X <- trt_X[, names(trt_beta)]

ref_trt_sdtemp <- nacl_data |> filter(Temp_Trt == ref_trt) |> distinct(sdtemp) |> pull(sdtemp)
baseline_grid <- tibble(TTD_Temp_Trt = factor(levels(trt_grid$TTD_Temp_Trt), levels = levels(trt_grid$TTD_Temp_Trt)),
                         sdtemp = ref_trt_sdtemp)
X_baseline_by_level <- model.matrix(~ sdtemp * TTD_Temp_Trt, data = baseline_grid)[, names(trt_beta)]
rownames(X_baseline_by_level) <- as.character(baseline_grid$TTD_Temp_Trt)
X_baseline <- X_baseline_by_level[as.character(trt_grid$TTD_Temp_Trt), ]

X_diff <- trt_X - X_baseline
log_hr <- as.vector(X_diff %*% trt_beta)
se <- sqrt(rowSums((X_diff %*% trt_V) * X_diff))

hazard_pred <- trt_grid |>
  mutate(HR = exp(log_hr),
         lwr = exp(log_hr - 1.96 * se),
         upr = exp(log_hr + 1.96 * se),
         TTD_Temp_Trt = as.numeric(as.character(TTD_Temp_Trt)))

# Model 3's fitted curve (only in the significant facet) drawn on top of
# Model 2's individual per-treatment estimates, both on the same "vs
# ref_trt" scale. Styling matches FigX_TTDvsSD.png (p.ttd in 2_TTD.R).
p.hazard.sdtemp <- ggplot() +
  geom_ribbon(data = hazard_pred, aes(x = sdtemp, ymin = lwr, ymax = upr),
              fill = 'grey60', alpha = 0.3) +
  geom_line(data = hazard_pred, aes(x = sdtemp, y = HR),
            color = 'black', linetype = 2, linewidth = 0.3) +
  geom_pointrange(data = trt_hr, aes(x = sdtemp, y = HR, ymin = lwr, ymax = upr, fill = meantemp),
                   shape = 21, color = 'grey30', stroke = 0.2) +
  geom_hline(yintercept = 1, linetype = 2, linewidth = 0.3) +
  scale_y_log10() +
  scale_fill_gradientn(colours = color('smoothrainbow')(20)[8:20], name = 'Mean\nTemp (°C)') +
  ylab(paste0('Hazard Ratio (vs ', ref_trt,')')) +
  xlab('SD Temperature (°C)') +
  theme_bw(base_size = 9) +
  facet_wrap(~TTD_Temp_Trt, ncol = 2,
             labeller = label_bquote(Temp == .(TTD_Temp_Trt) * degree * C)); p.hazard.sdtemp

ggsave(plot = p.hazard.sdtemp, 'figures/FigX_HazardBySDtemp.png', width = 6.5, height = 2, dpi = 500)
