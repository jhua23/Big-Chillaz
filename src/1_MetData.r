library(tidyverse)
library(lubridate)
library(slider)

met <- read_csv("data/meteorology/ntl20_v13.csv")

# restrict to spring
met_spring <- met %>%
  filter(month(sampledate) %in% 3:6) %>%
  group_by(sampledate) %>%                      # daily mean first if sub-daily data
  summarize(temp = mean(max_air_temp_adjusted, na.rm = TRUE)) %>%
  ungroup() |> 
  filter(year(sampledate) >= 1960)

# rolling 14-day windows
windows <- met_spring %>%
  mutate(
    mean14 = slide_dbl(temp, mean, .before = 13, .complete = TRUE, na.rm = TRUE),
    sd14   = slide_dbl(temp, sd,   .before = 13, .complete = TRUE, na.rm = TRUE)
  ) %>%
  mutate(start = lag(sampledate, 13),
         end   = sampledate)

# Histograms of SDs in spring 
ggplot(windows) +
  geom_histogram(aes(x = sd14), fill = 'gold', col = 'black', binwidth = 1)

mu = 16.5
sigma1 = 3
sigma2 = 6.5

# Target 1
target1 <- windows %>%
  mutate(score = abs(mean14 - mu) + abs(sd14 - sigma1)) %>%
  arrange(score)
target1 %>% select(start, end, mean14, sd14) %>% slice(1:5)

# Target 2: mean = 15.1, sd = 7.5
target2 <- windows %>%
  mutate(score = abs(mean14 - mu) + abs(sd14 - sigma2)) %>%
  arrange(score)

target2 %>% select(start, end, mean14, sd14) %>% slice(1:5)

#### Capture targets #####
temp1 = met_spring |> filter(sampledate >= target1$start[1] & sampledate <= target1$end[1]) %>%
  mutate(day = row_number())
mean(temp1$temp)
sd(temp1$temp)
temp2 = met_spring |> filter(sampledate >= target2$start[1] & sampledate <= target2$end[1]) %>%
  mutate(day = row_number())

realtemps = temp1 |> bind_rows(temp2)
df_plot <- realtemps %>%
  mutate(year = year(sampledate)) %>%
  group_by(year) %>%
  mutate(start_date = min(sampledate)) %>%
  ungroup()

###
df_plot <- realtemps %>%
  mutate(year = year(sampledate)) %>%
  group_by(year) %>%
  mutate(start_date = first(sampledate),
         label = paste0("(", start_date, ")")) %>%
  ungroup()

# summarize each window
df_stats <- df_plot %>%
  group_by(label) %>%
  summarize(
    mean_temp = mean(temp, na.rm = TRUE),
    sd_temp = sd(temp, na.rm = TRUE)
  )


p.met = ggplot(df_plot, aes(x = day, y = temp, group = label, color = label)) +
  # SD envelope as rectangle
  geom_rect(data = df_stats[1,], aes(xmin = 1, xmax = 14,
      ymin = mean_temp - sd_temp,
      ymax = mean_temp + sd_temp, fill = label), alpha = 0.15, inherit.aes = FALSE) +
  # SD envelope as rectangle
  geom_rect(data = df_stats[2,], aes(xmin = 1, xmax = 14,
     ymin = mean_temp - sd_temp,
     ymax = mean_temp + sd_temp, fill = label), alpha = 0.35, inherit.aes = FALSE) +
  # mean line
  geom_hline(data = df_stats, aes(yintercept = mean_temp, color = label),
    linetype = "dashed", linewidth = 0.8) +
  # +1 SD
  geom_hline(data = df_stats, aes(yintercept = mean_temp + sd_temp, color = label),
    linetype = "dotted", linewidth = 0.8) +
  # -1 SD
  geom_hline(data = df_stats, aes(yintercept = mean_temp - sd_temp, color = label),
             linetype = "dotted", linewidth = 0.8) +
  geom_line(linewidth = 0.7) +
  geom_point() +
  scale_color_manual(values = c('red4','lightblue4')) +
  scale_fill_manual(values = c('red4','lightblue3'), guide = "none") +
  scale_x_continuous(breaks = 0:14, expand = c(0, 0)) +
  labs(x = "2-week period",
    y = "Air Temperature (°C)",
    color = "Window start") +
  theme_bw(base_size = 9) +
  theme(legend.position = c(0.4,0.05),
        legend.background = element_blank(),
        legend.direction = 'horizontal',
        legend.title = element_blank(), 
        legend.text = element_text(size = 7),
        legend.key.height = unit(0.3,'cm')); p.met

ggsave(plot = p.met, 'figures/FigX_RealTemps.png', width = 3, height = 2.5, dpi = 500)



