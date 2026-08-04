# Load packages
library(tidyverse)
library(patchwork)
library(lemon)
library(khroma)

source('src/functions/renameTreatments.R')
source('src/functions/facet_theme_nice.R')
# All temperature data were previously manipulated using 0_Temperature scripts

# Load temperature data for experiments
temp.exp1 = read_csv('Data/TemperatureTreatment_Exp1.csv') |> 
  mutate(date_time = as.POSIXct(date_time, tz = "America/Chicago")) |> 
  mutate(days_since_start = as.numeric(date_time - min(date_time),
                                       units = "days")) 
temp.exp2 = read_csv('Data/TemperatureTreatment_Exp2.csv') |> 
  mutate(date_time = as.POSIXct(date_time, tz = "America/Chicago")) |> 
  mutate(days_since_start = as.numeric(date_time - min(date_time),
                                       units = "days")) 
temp.exp3 = read_csv('Data/TemperatureTreatment_Exp3.csv') |> 
  mutate(date_time = as.POSIXct(date_time, tz = "America/Chicago")) |> 
  mutate(days_since_start = as.numeric(date_time - min(date_time),
                                       units = "days")) 

# Calculate mean and sd of microcosm temperatures 
temp_final <- temp.exp1 |> 
  bind_rows(temp.exp2, temp.exp3) |> 
  group_by(Temp_Trt) |> 
  mutate(sdtemp = sd(Temp, na.rm = T), meantemp = mean(Temp, na.rm = T)) |> 
  mutate(days_since_start = as.numeric(date_time - min(date_time),
                                       units = "days")) |>
  mutate(Temp_Trt = factor(Temp_Trt, levels = c("3H", "3L", "A5", "A8", "A12", "A18", "A24","X12",
                                                  "B5", "B8", "B12", "B18", "B24", 
                                                "A", "B", "C", "D", "E", "F"))) |> 
  label_treatments() |> 
  ungroup()

# ###### Calculate thermal exposure #########
trt_rate = temp_final |> group_by(Temp_Trt, Trt_Label) %>%
  summarise(
    meantemp = mean(Temp),
    sdtemp = sd(Temp),
    cv = sdtemp / meantemp)

ann_df <- temp_final |>
  group_by(Trt_Label) |>
  summarise(sdtemp = first(sdtemp), .groups = "drop") |>
  mutate(label = paste0("SD = ", round(sdtemp, 2)))

ggplot(temp_final) +
  geom_path(aes(x = days_since_start, y = meantemp, group = Trt_Label), linetype = 3) +
  geom_path(aes(x = days_since_start, y = Temp, group = Trt_Label, col = sdtemp)) +
  scale_colour_gradientn(colours = c("#fcbba1", "#fc9272", "#fb6a4a", "#de2d26", "#a50f15","#421401"), 
                         limits = c(2,7.6)) +
  geom_path(data = temp_final |> mutate(Temp = if_else(data_type == 'reconstructed', Temp, NA)), 
            aes(x = days_since_start, y = Temp, group = Trt_Label), col = 'gold') +
  # ylim(4.8, 25) +
  scale_x_continuous(breaks = seq(0,15,by = 2)) +
  geom_text(data = ann_df,
    aes(x = 14, y = 5, label = label),
    hjust = 1, vjust = 0, size = 2) +
  facet_wrap(~Trt_Label, nrow = 5) +
  ylab('Temperature (°C)') +
  xlab('Day in Phase 1') +
  theme_bw(base_size = 9) +
  facet_theme_nice +
  theme(legend.position = 'none')

ggsave('figures/FigS_tempprofiles.png', width = 6.5, height = 4, dpi = 500)


######## Daily temperature tile plot ##############
temp_day = temp_final |> 
  mutate(days = floor(days_since_start) + 1) |> 
  group_by(Temp_Trt, days, meantemp, sdtemp) |> 
  summarise(tempday = mean(Temp)) |> 
  ungroup()

temp_day <- temp_day |> 
  label_treatments()

max(temp_day$tempday)
min(temp_day$tempday)

p.tiles = ggplot(temp_day) +
  geom_tile(aes(x = days, y = Trt_Label, fill = tempday), col = 'black') +
  geom_hline(aes(yintercept = 2.5), linetype = 2) +
  geom_hline(aes(yintercept = 13.5), linetype = 2) +
  scale_fill_gradientn(colours = color("BuRd")(20),name = 'Temp (°C)',
                       breaks = 5:25,
                       labels = function(x) ifelse(x %% 5 == 0, x, "")) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(expand = c(0,0)) +
  ylab('Embryonic Temperature Treatment') +
  xlab('Day in Phase 1') +
  # geom_text(data = distinct(temp_day, Trt_Label, meantemp, sdtemp),
  #           aes(x = 16.6, y = Trt_Label, label = paste0(round(meantemp, 1),'(',round(sdtemp, 1),')')), hjust = 1, size = 2)  +
  geom_text(data = distinct(temp_day, Trt_Label, meantemp, sdtemp),
    aes(x = 17.1, y = Trt_Label, label = sprintf("%.1f (%.1f)", meantemp, sdtemp)),
    hjust = 0,size = 2) +
  coord_cartesian(xlim = c(0, 16.8), clip = "off") +
  theme_bw(base_size = 9) +
  theme(axis.text.y = element_text(hjust = 0),
        plot.margin = margin(5.5, 30, 0, 5.5),
        legend.margin = margin(t = -2),
        # legend.box.margin = margin(t = -2),
        legend.position = 'bottom',
        legend.key.height = unit(0.2,'cm'),
        legend.title = element_text(size = 7),
        legend.text = element_text(size = 7)); p.tiles

ggsave(plot = p.tiles, 'figures/FigX_tempTiles.png', width = 3, height = 3, dpi = 500)



