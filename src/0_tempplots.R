# Load packages
library(tidyverse)
library(patchwork)
library(lemon)
library(khroma)

source('src/functions/ratefunction.r')
source('src/0_lilTemps.R')

# Load temperature data for microcosms 
temp = read_csv('Data/ChillazOG_Remix_Microcosm_Temperature_logger.csv') |> 
  filter(study != 'microcosm') |> 
  rename(Temp_Trt = trt)

# When do they all end? 
temp |> group_by(Temp_Trt) |> 
  arrange(desc(Date.Time)) |> 
  slice(1) |> 
  arrange(Date)

ggplot(temp) +
  geom_path(aes(x = Date.Time, y = Temp)) +
  facet_wrap(~Temp_Trt)

# Temperature data from pools
pools = read_csv('Data/ChillazOG_Remix_TTD_Temperature_logger.csv') |> 
  group_by(study, trt_temp, trt) |> 
  mutate(days_since_start = as.numeric(Date.Time - min(Date.Time),
                                       units = "days")) 
pools.mean = pools |> group_by(study, trt_temp, trt) |> 
  summarise(meantemp = mean(Temp), sdtemp = sd(Temp)); pools.mean
 
table(pools$study)
table(pools$trt_temp)

pools.og = pools |> filter(study == 'OG')
pools.remix = pools |> filter(study == 'Remix')

ggplot(pools.og) +
  geom_path(aes(x = days_since_start, y = Temp, col = trt, group = trt)) +
  geom_path(data = pools.remix, aes(x = days_since_start, y = Temp, 
                                    col = trt, group = trt))

# Calculate mean and sd of microcosm temperatures 
temp_final <- temp |> 
  bind_rows(lil.temp) |> 
  group_by(Temp_Trt) |> 
  mutate(sdtemp = sd(Temp, na.rm = T), meantemp = mean(Temp, na.rm = T)) |> 
  mutate(days_since_start = as.numeric(Date.Time - min(Date.Time),
                                       units = "days")) |>
  mutate(Temp_Trt = factor(Temp_Trt, levels = c("1H", "1L", "A5", "A8", "A12", "A18", "A24","X12",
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
  xlab('Days in Microcosm') +
  theme_bw(base_size = 9) +
  theme(#axis.title.x = element_blank(),
        legend.title = element_text(size = 8),
        legend.key.height = unit(0.4,'cm')); p2

p3 =  ggplot(temp_final |> filter(study == 'LC')) +
  geom_path(aes(x = days_since_start, y = meantemp, group = Temp_Trt), linetype = 3) +
  geom_path(aes(x = days_since_start, y = Temp, group = Temp_Trt, col = sdtemp)) +
  ylim(4.8, 25) +
  scale_colour_gradientn(colours = c("#fcbba1", "#fc9272", "#fb6a4a", "#de2d26", "#a50f15","#421401"), 
                         limits = c(2,7.6), name = 'Temp SD') +
  scale_x_continuous(breaks = c(0,5,10)) +
  facet_wrap(~Temp_Trt_label, nrow = 2) +
  ylab('Temperature °C)') +
  xlab('Days in Microcosm') +
  theme_bw(base_size = 9) +
  theme(#axis.title.x = element_blank(),
    legend.title = element_text(size = 8),
    legend.key.height = unit(0.4,'cm')); p3

# lemon::gtable_show_names(ggplotGrob(p2))
p3 = lemon::reposition_legend(
  p2, position = "center",
  panel = "panel-6-2")  # usually the empty last facet


layout <- "
AA
BB
"
p1 + p3 +
  plot_layout(design = layout, heights = c(0.7,2))

ggsave('figures/FigX_tempprofiles.png', width = 6.5, height = 4, dpi = 500)

temp.10 = temp_final |> group_by(Temp_Trt) |> 
  # filter(Temp != 21.5) |> 
  mutate(usetemp = if_else(Temp > 10, Temp, 0)) |> 
  summarise(totalTemp10 = sum(usetemp), sdtemp = sd(Temp), meantemp = mean(Temp)) |> 
  arrange(totalTemp10)

######## Daily temperature tile plot ##############
temp_day = temp_final |> 
  mutate(days = floor(days_since_start)) |> 
  group_by(Temp_Trt, days, meantemp, sdtemp) |> 
  summarise(tempday = mean(Temp)) |> 
  mutate(t16 = tempday - 16) |> 
  ungroup()

max(temp_day$tempday)
min(temp_day$tempday)

p.tiles = ggplot(temp_day) +
  geom_tile(aes(x = days, y = Temp_Trt, fill = tempday), col = 'black') +
  scale_fill_gradientn(colours = color("BuRd")(20),name = 'Temp (°C)',
                       breaks = 5:25,
                       labels = function(x) ifelse(x %% 5 == 0, x, "")) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(limits = c(0,15.8), expand = c(0,0)) +
  ylab('Temperature Treatment') +
  xlab('Days in Microcosm') +
  geom_text(data = distinct(temp_day, Temp_Trt, meantemp, sdtemp),
            aes(x = 15.6, y = Temp_Trt, label = paste0(round(meantemp, 1),'(',round(sdtemp, 1),')')), hjust = 1, size = 2)  +
  theme_bw(base_size = 9) +
  theme(legend.position = 'bottom',
        legend.key.height = unit(0.2,'cm'),
        legend.title = element_text(size = 7),
        legend.text = element_text(size = 7))

ggsave(plot = p.tiles, 'figures/FigX_tempTiles.png', width = 3, height = 3, dpi = 500)



