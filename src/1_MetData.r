library(tidyverse)
library(lubridate)
library(slider)
source('src/functions/facet_theme_nice.R')

# met <- read_csv("data/meteorology/ntl20_v13.csv") |> mutate(mean = (max_air_temp_adjusted + min_air_temp_adjusted)/2)

met <- read_csv("data/meteorology/ntl20_v13.csv") |> 
  mutate(dailyrange = max_air_temp_adjusted - min_air_temp_adjusted) |> 
  select(sampledate, avg_air_temp_adjusted, dailyrange)
met.2024 = read_csv('Data/meteorology/4346456.csv') |> 
  mutate(avg_air_temp_adjusted = (TMAX + TMIN)/2) |> 
  mutate(dailyrange = TMAX - TMIN) |> 
  select(sampledate = DATE, avg_air_temp_adjusted, TMIN)
  
met = met |> bind_rows(met.2024)

# restrict to spring
met_spring <- met %>%
  filter(month(sampledate) %in% 3:4) %>%
  group_by(sampledate) %>%                      # daily mean first if sub-daily data
  summarize(temp = mean(avg_air_temp_adjusted, na.rm = TRUE)) %>%
  ungroup() |> 
  filter(year(sampledate) >= 1960)

# rolling 14-day windows
windows <- met_spring %>%
  filter(yday(sampledate) > 80) |> 
  mutate(
    mean14 = slide_dbl(temp, mean, .before = 13, .complete = TRUE, na.rm = TRUE),
    sd14   = slide_dbl(temp, sd,   .before = 13, .complete = TRUE, na.rm = TRUE)
  ) %>%
  mutate(start = lag(sampledate, 13),
         end   = sampledate)

# Histograms of SDs in spring 
ggplot(windows) +
  geom_histogram(aes(x = sd14), fill = 'gold', col = 'black', binwidth = 1)

mu = 15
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
temp2 = met_spring |> filter(sampledate >= target2$start[1] & sampledate <= target2$end[1]) %>%
  mutate(day = row_number())
realtemps = temp1 |> bind_rows(temp2)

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


################# Is spring variability increasing ####################

# March/April mean temperatures are increasing 
spring.met = met %>% 
  filter(year(sampledate) > 1900) |>
  filter(month(sampledate) %in% c(3,4)) %>%
  group_by(year = year(sampledate)) %>%
  arrange(sampledate) |> 
  summarise(meantemp = mean(avg_air_temp_adjusted),
            sd = sd(avg_air_temp_adjusted)) 

p.spring.mean = ggplot(spring.met) + 
  geom_smooth(aes(x = year, y = meantemp), method = 'lm', col = 'black') +
  geom_point(aes(x = year, y = meantemp), shape = 21, fill = 'lightblue3') +
  ylab('Mean March-April temperature (°C)') +
  theme_bw(base_size = 9) +
  theme(axis.title.x = element_blank()) +
  facet_theme_nice 

summary(lm(meantemp ~ year, data = spring.met))


# Daily standard deviation of temperature 
dailySD = met |> 
  group_by(doy = yday(sampledate)) |> 
  summarise(sd = sd(avg_air_temp_adjusted, na.rm = T))

p.dailySD = ggplot(dailySD) +
  geom_point(aes(x = doy, y = sd), shape = 21, fill = 'lightblue3') +
  annotate("segment", x = 120, xend = 65, y = 6, yend = 7,
    arrow = arrow(length = unit(0.25, "cm"))) +
  scale_x_date(date_labels = "%b", date_breaks = "1 month") +
  ylab('Daily temperature SD (°C)') +
  theme_bw(base_size = 9) +
  theme(axis.title.x = element_blank()) +
  facet_theme_nice 

plot_grid(
  p.spring.mean,
  p.dailySD,
  ncol = 2,
  labels = c("(a)", "(b)"),
  label_size = 8
)
ggsave('figures/FigS_MadisonMet.png', width = 6.5, height = 2.5, dpi = 500)

