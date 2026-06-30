# Load packages
library(tidyverse)
library(patchwork)
library(lemon)
library(khroma)

source('src/functions/ratefunction.r')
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
  # mutate(Temp_Trt_label = paste0(Temp_Trt,', ', round(sdtemp,1))) |> 
  mutate(
    # Create more descriptive names
    Trt_Label = case_when(
      # Experiment 3 (LC)
      Temp_Trt == "3H"  ~ "E3_H",
      Temp_Trt == "3L"  ~ "E3_L",
      # Experiment 2 (Remix)
      Temp_Trt == "A5"  ~ "E2_B5",
      Temp_Trt == "A8"  ~ "E2_B8",
      Temp_Trt == "A12" ~ "E2_B12",
      Temp_Trt == "A18" ~ "E2_B18",
      Temp_Trt == "A24" ~ "E2_B24",
      Temp_Trt == "B5"  ~ "E2_D5",
      Temp_Trt == "B8"  ~ "E2_D8",
      Temp_Trt == "B12" ~ "E2_D12",
      Temp_Trt == "B18" ~ "E2_D18",
      Temp_Trt == "B24" ~ "E2_D24",
      Temp_Trt == "X12" ~ "E2_C12",
      # Experiment 1 (OG)
      Temp_Trt == "A"   ~ "E1_A",
      Temp_Trt == "B"   ~ "E1_B",
      Temp_Trt == "C"   ~ "E1_C",
      Temp_Trt == "D"   ~ "E1_D",
      Temp_Trt == "E"   ~ "E1_E",
      Temp_Trt == "F"   ~ "E1_F"
    )
  ) |> 
  # Set factor level order to keep them grouped by experiment in the tile plot
  mutate(Trt_Label = factor(Trt_Label, levels = c(
    # Experiment 1
    "E1_A", "E1_B", "E1_C", "E1_D", "E1_E", "E1_F",
    # Experiment 2
    "E2_B5", "E2_B8", "E2_B12", "E2_B18", "E2_B24",
    "E2_D5", "E2_D8", "E2_D12", "E2_D18", "E2_D24",
    "E2_C12",
    # Experiment 3
    "E3_H", "E3_L"))) |> 
  ungroup()

# Add hypothetical performance 
performance <- predict(nls_fit, newdata = data.frame(temperature_C = temp_final$Temp))
temp_final$performance = performance

# ###### Calculate thermal exposure #########
trt_rate = temp_final |> group_by(Temp_Trt, Trt_Label) %>%
  summarise(
    meantemp = mean(Temp),
    sdtemp = sd(Temp),
    exposure = sum(performance * (5/60)),
    mean_perf = mean(performance),
    perf_sd = sd(performance, na.rm = TRUE),
    cv = sdtemp / meantemp)

ann_df <- temp_final |>
  group_by(Trt_Label) |>
  summarise(sdtemp = first(sdtemp), .groups = "drop") |>
  mutate(label = paste0("SD = ", round(sdtemp, 2)))

ggplot(temp_final) +
  # geom_path(aes(x = days_since_start, y = performance), col = 'navy') +
  geom_path(aes(x = days_since_start, y = meantemp, group = Trt_Label), linetype = 3) +
  geom_path(aes(x = days_since_start, y = Temp, group = Trt_Label, col = sdtemp)) +
  scale_colour_gradientn(colours = c("#fcbba1", "#fc9272", "#fb6a4a", "#de2d26", "#a50f15","#421401"), 
                         limits = c(2,7.6)) +
  # ylim(4.8, 25) +
  scale_x_continuous(breaks = seq(0,15,by = 2)) +
  geom_text(data = ann_df,
    aes(x = 14, y = 5, label = label),
    hjust = 1, vjust = 0, size = 2) +
  facet_wrap(~Trt_Label, nrow = 5) +
  ylab('Temperature (°C)') +
  xlab('Days in Microcosm') +
  theme_bw(base_size = 9) +
  theme(legend.position = 'none')

ggsave('figures/FigS_tempprofiles.png', width = 6.5, height = 4, dpi = 500)


######## Daily temperature tile plot ##############
temp_day = temp_final |> 
  mutate(days = floor(days_since_start) + 1) |> 
  group_by(Temp_Trt, days, meantemp, sdtemp) |> 
  summarise(tempday = mean(Temp)) |> 
  ungroup()

temp_day <- temp_day |> 
  mutate(
    # Create more descriptive names
    Trt_Label = case_when(
      # Experiment 3 (LC)
      Temp_Trt == "3H"  ~ "E3_H",
      Temp_Trt == "3L"  ~ "E3_L",
      # Experiment 2 (Remix)
      Temp_Trt == "A5"  ~ "E2_B5",
      Temp_Trt == "A8"  ~ "E2_B8",
      Temp_Trt == "A12" ~ "E2_B12",
      Temp_Trt == "A18" ~ "E2_B18",
      Temp_Trt == "A24" ~ "E2_B24",
      Temp_Trt == "B5"  ~ "E2_D5",
      Temp_Trt == "B8"  ~ "E2_D8",
      Temp_Trt == "B12" ~ "E2_D12",
      Temp_Trt == "B18" ~ "E2_D18",
      Temp_Trt == "B24" ~ "E2_D24",
      Temp_Trt == "X12" ~ "E2_C12",
      # Experiment 1 (OG)
      Temp_Trt == "A"   ~ "E1_A",
      Temp_Trt == "B"   ~ "E1_B",
      Temp_Trt == "C"   ~ "E1_C",
      Temp_Trt == "D"   ~ "E1_D",
      Temp_Trt == "E"   ~ "E1_E",
      Temp_Trt == "F"   ~ "E1_F"
    )
  ) |> 
  # Set factor level order to keep them grouped by experiment in the tile plot
  mutate(Trt_Label = factor(Trt_Label, levels = c(
    # Experiment 1
    "E1_A", "E1_B", "E1_C", "E1_D", "E1_E", "E1_F",
    # Experiment 2
    "E2_B5", "E2_B8", "E2_B12", "E2_B18", "E2_B24",
    "E2_D5", "E2_D8", "E2_D12", "E2_D18", "E2_D24",
    "E2_C12",
    # Experiment 3
    "E3_H", "E3_L")))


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
  scale_x_continuous(limits = c(0,16.8), expand = c(0,0)) +
  ylab('Temperature Treatment') +
  xlab('Days in Microcosm') +
  geom_text(data = distinct(temp_day, Trt_Label, meantemp, sdtemp),
            aes(x = 16.6, y = Trt_Label, label = paste0(round(meantemp, 1),'(',round(sdtemp, 1),')')), hjust = 1, size = 2)  +
  theme_bw(base_size = 9) +
  theme(axis.text.y = element_text(hjust = 0),
        legend.position = 'bottom',
        legend.key.height = unit(0.2,'cm'),
        legend.title = element_text(size = 7),
        legend.text = element_text(size = 7)); p.tiles

ggsave(plot = p.tiles, 'figures/FigX_tempTiles.png', width = 3, height = 3, dpi = 500)



