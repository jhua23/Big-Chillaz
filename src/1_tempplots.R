library(tidyverse)
library(patchwork)

source('src/functions/ratefunction.r')

temp = read_csv('Data/ChillazOG_Remix_Microcosm_Temperature_logger.csv') |> 
  filter(study != 'microcosm') |> 
  rename(Temp_Trt = trt)
table(temp$study)
table(temp$trt)

ggplot(temp) +
  geom_path(aes(x = Date.Time, y = Temp)) +
  facet_wrap(~Temp_Trt)

# 
#   mutate(Temp = if_else(Temp_Trt %in% c('A24', 'B24', 'A18', 'B18') & is.na(Temp) & 
#                           Date.Time <= as.POSIXct('2026-04-25 12:00'), 21.5, Temp)) 
# target_Temp_Trts <- c("A24", "B24", "A18", "B18")
# end_time <- as.POSIXct("2026-04-25 12:00")
# 
# df_extend <- temp %>%
#   filter(Temp_Trt %in% target_Temp_Trts) %>%
#   group_by(Temp_Trt) %>%
#   complete(
#     Date.Time = seq(min(Date.Time),
#                     end_time,
#                     by = "5 min")
#   ) %>%
#   fill(Temp_Trt, pulse_time, study, .direction = "down") %>%
#   mutate(Temp = if_else(is.na(Temp), 21.5, Temp)) |> 
#   ungroup()

# df_other <- temp %>%
#   filter(!Temp_Trt %in% target_Temp_Trts)

temp_final <- temp |> 
  group_by(Temp_Trt) |> 
  mutate(sdtemp = sd(Temp), meantemp = mean(Temp)) |> 
  mutate(days_since_start = as.numeric(Date.Time - min(Date.Time),
                                       units = "days")) |>
  mutate(Temp_Trt = factor(Temp_Trt, levels = c("A5", "A8", "A12", "A18", "A24","X12",
                                                  "B5", "B8", "B12", "B18", "B24", 
                                                "A", "B", "C", "D", "E", "F"))) |> 
  # mutate(Temp_Trt_label = paste0(Temp_Trt,', ', round(sdtemp,1))) |> 
  mutate(
    Temp_Trt_label = factor(
      paste0(Temp_Trt, ", SD = ", round(sdtemp, 1)),
      levels = paste0(levels(Temp_Trt), ", SD = ", 
                      tapply(sdtemp, Temp_Trt, mean, na.rm = TRUE)[levels(Temp_Trt)] |> round(1)))) |> 
  ungroup()

# Add hypothetical performance 
performance <- predict(nls_fit, newdata = data.frame(temperature_C = temp_final$Temp))
temp_final$performance = performance

# ###### Calculate thermal exposure #########
trt_rate = temp_final |> group_by(Temp_Trt) %>%
  summarise(
    meantemp = mean(Temp),
    sdtemp = sd(Temp),
    exposure = sum(performance * (5/60)),
    mean_perf = mean(performance),
    perf_sd = sd(performance, na.rm = TRUE),
    cv = sdtemp / meantemp
    # perf_p10 = quantile(performance, 0.10),
    # perf_p90 = quantile(performance, 0.90)
  )

p1 = ggplot(temp_final |> filter(study == 'OG')) +
  # geom_path(aes(x = days_since_start, y = performance), col = 'navy') +
  geom_path(aes(x = days_since_start, y = meantemp, group = Temp_Trt), linetype = 3) +
  geom_path(aes(x = days_since_start, y = Temp, group = Temp_Trt, col = sdtemp)) +
  scale_colour_gradientn(colours = c("#fcbba1", "#fc9272", "#fb6a4a", "#de2d26", "#a50f15","#421401"), 
                         limits = c(2,7.6)) +
  # ylim(4.8, 25) +
  scale_x_continuous(breaks = c(0,5,10)) +
  facet_wrap(~Temp_Trt_label, nrow = 1) +
  ylab('Temperature °C)') +
  theme_bw(base_size = 9) +
  theme(legend.position = 'none') +
  theme(axis.title.x = element_blank()); p1

p2 = ggplot(temp_final |> filter(study == 'remix')) +
  geom_path(aes(x = days_since_start, y = meantemp, group = Temp_Trt), linetype = 3) +
  geom_path(aes(x = days_since_start, y = Temp, group = Temp_Trt, col = sdtemp)) +
  ylim(4.8, 25) +
  scale_colour_gradientn(colours = c("#fcbba1", "#fc9272", "#fb6a4a", "#de2d26", "#a50f15","#421401"), 
                         limits = c(2,7.6), name = 'Temp SD') +
  scale_x_continuous(breaks = c(0,5,10)) +
  facet_wrap(~Temp_Trt_label, nrow = 2) +
  ylab('Temperature °C)') +
  theme_bw(base_size = 9) +
  theme(axis.title.x = element_blank())

layout <- "
AA
BC
"
p1 + p2 + plot_spacer() +
  plot_layout(design = layout, widths = c(20,0.5), heights = c(1,2))

ggsave('figures/Fig1_tempprofiles.png', width = 6.5, height = 4, dpi = 500)

temp.10 = temp_final |> group_by(Temp_Trt) |> 
  # filter(Temp != 21.5) |> 
  mutate(usetemp = if_else(Temp > 10, Temp, 0)) |> 
  summarise(totalTemp10 = sum(usetemp), sdtemp = sd(Temp), meantemp = mean(Temp)) |> 
  arrange(totalTemp10)
