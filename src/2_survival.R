
################# Survival #####################
library(survival)
library(survminer)
library(broom)

# dat <- ttd.clean |>
#   filter(TTD_Trt == "NaCl")

fit <- survfit(
  Surv(TTD_Hr) ~ sdtemp,
  data = ttd.clean |> filter(TTD_Trt == "NaCl", TTD_Temp_Trt == '20', !is.na(TTD_Hr))
)

survival.20 <- broom::tidy(fit) |> 
  mutate(sdtemp = parse_number(strata))

ggplot(survival.20,
       aes(time, estimate, color = sdtemp, group = sdtemp)) +
  # geom_step(linewidth = 1) +
  geom_step(linewidth = 1, 
            position = position_jitter(width = 0.02, height = 0.02)) +
  scale_color_met_c('Tam') +
  labs(x = "Time (h)",
       y = "Survival probability") +
  theme_bw()

# Hazard Ratio #
fit <- coxph(
  Surv(TTD_Hr, Status) ~ factor(sdtemp),
  data = ttd.clean
)
summary(fit)
exp(coef(fit))


###########################################
##### Cox Proportional Hazards Models #####
###########################################

#NOTE: These models are all broken up to test Jess's results (where the data was more combined) -- we had similar findings
#NOTE: Moving forward we should combine some of these models -- the only problem would be if 2025 TTDs were included in this analysis 
library(vegan)
library(ggforce)
library(coxphf)
library(survival)
library(survminer)
library(ggh4x)
library(ggeffects)
library(survminer)

mod.data = ttd.clean |> filter(!is.na(TTD_Hr), !is.na(Status))
  # mutate(trt_clean = if_else(TTD_Trt != 'NaCl', 'Control', trt_clean)) |> 
  # mutate(trt_clean = factor(trt_clean, levels = c('Control', "A5", "A8", "A12", "A18", "A24","X12",
  #                                                 "B5", "B8", "B12", "B18", "B24", "A", "B", "C", "D", "E", "F")))

#Pulse Early 20C TTD
pulse.mod.20 <- coxphf(Surv(TTD_Hr, Status) ~ as.factor(Temp_Trt),
                       maxstep = .1,
                       maxit = 1000,
                       data = mod.data |>  filter(TTD_Temp_Trt == 20))

pulse.mod.11 <- coxphf(Surv(TTD_Hr, Status) ~ as.factor(Temp_Trt),
                       maxstep = .1,
                       maxit = 1000,
                       data = mod.data |>  filter(TTD_Temp_Trt == 11))

coef_df <- tibble(Temp_Trt = names(coef(pulse.mod.20)),
                  coef_20 = exp(coef(pulse.mod.20)),
                  coef_11 = exp(coef(pulse.mod.11))) |> 
  mutate(Temp_Trt = sub("as.factor\\(Temp_Trt\\)", "", Temp_Trt))

coef_long = trt_rate |> left_join(coef_df) |> 
  pivot_longer(cols = coef_20:coef_11) |> 
  mutate(TTD_Temp_Trt = readr::parse_number(name))

# Linear model
lm_df <- coef_long %>% 
  group_by(TTD_Temp_Trt) %>% 
  group_modify(~{
    model <- lm(value ~ sdtemp, data = .x)
    bind_cols(
      broom::tidy(model),
      broom::glance(model) %>% select(r.squared))}) %>% 
  ungroup()


sig_df <- lm_df %>%
  filter(term == "sdtemp") %>%
  filter(p.value < 0.05)

p.hazard = ggplot(coef_long) +
  geom_smooth(data = subset(coef_long, TTD_Temp_Trt %in% sig_df$TTD_Temp_Trt), 
              aes(x = sdtemp, y = value), method = 'lm', color = 'black', linetype = 2, linewidth = 0.3) +
  geom_point(aes(x = sdtemp, y = value, fill = meantemp), shape = 21, stroke = 0.2, size = 2, alpha = 0.8) +
  ylab('Hazard Ratio (Expß)') +
  xlab('SD Temperature (°C)') +
  # scale_fill_gradientn(colours = c("#fcbba1", "#fc9272", "#fb6a4a", "#de2d26", "#a50f15","#421401"), name = 'Mean\nTemp (°C)') +
  scale_fill_gradientn(colours = color("smoothrainbow")(20)[8:20], name = 'Mean\nTemp (°C)') +
  scale_color_gradientn(colours = color("smoothrainbow")(20)[8:20]) +
  theme_bw(base_size = 9) +
  facet_wrap(~TTD_Temp_Trt, ncol = 2,
             labeller = label_bquote(Temp == .(TTD_Temp_Trt) * degree * C)); p.hazard

ggsave(plot = p.hazard, 'figures/FigX_HazardRatios.png', width = 6.5, height = 2, dpi = 500)

