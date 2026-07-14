library(tidyverse)
library(purrr)
library(nls2)
source('src/functions/fitRecovery_Exp1.R')

# data files from room loggers
loggerfiles = list.files('Data/RawLoggerData/Experiment1/', pattern = '.csv',full.names = TRUE)
# Read in timeline file
timeline = read_csv('Data/RawLoggerData/Logger_Timeline.csv', skip = 1) |> 
  filter(Experiment == 'Experiment 1') |> 
  mutate(across(where(is.POSIXct),
      ~ force_tz(.x, tzone = "America/Chicago")))

# read files 
logger.list <- lapply(loggerfiles, readr::read_csv)
names = c('A','B','C','D','E','F')

logger.clean <- lapply(seq_along(logger.list), function(i) {
  logger.list[[i]] %>%
    select(2, 3) %>%
    rename(
      date_time = 1,
      Temp = 2
    ) %>%
    mutate(
      date_time = mdy_hm(date_time, tz = "America/Chicago"),
      Temp_Trt = names[i]
    ) %>%
    filter(!is.na(Temp)) 
})

# Bind list and crop times to start and stop of pool 
logger.df = bind_rows(logger.clean) |>
  left_join(timeline |> select(2:6)) |>
  filter(date_time >= Temp_pool_start) |>
  filter(date_time <= Ramp_up_end) |>
  mutate(data_type = "real")

ggplot(logger.df) +
  geom_path(aes(x = date_time, y = Temp, col = Temp_Trt, group = Temp_Trt))

# Get parameters for room temperature
# logger  mean    sd
# 1 Back    20.4 0.118 (A and C)
# 2 Front   19.8 0.168 (B and D)
# 3 Middle  20.1 0.140 (F and E)

params <- tibble(
  Temp_Trt = c("A", "B", "C", "D", "E", "F"),
  mu     = c(20.4, 19.8, 20.4, 19.8, 20.1, 20.1),
  sigma  = c(0.118, 0.168, 0.118, 0.168, 0.140, 0.140)) |> 
  left_join(timeline |> select(Temp_Trt, Room_temp_start, Room_temp_end))


# Ramp temps
logger.ramp = logger.df |> 
  filter(date_time >= Ramp_up_start) |> 
  filter(date_time <= Ramp_up_end) |> 
  left_join(params)

ggplot(logger.ramp) +
  geom_path(aes(x = date_time, y = Temp, col = Temp_Trt, group = Temp_Trt))

# Fit temp ramp up to room temp (source function)
logger.extended <- logger.ramp %>%
  group_split(Temp_Trt) %>%
  map_dfr(extend_to_mu)

# Estimate k value, needed 
exp1_k = logger.ramp %>%
  group_by(Temp_Trt) %>%
  summarise(k = estimate_k(cur_data()))

ggplot(logger.extended) +
  geom_path(aes(x = date_time, y = Temp, col = Temp_Trt, group = Temp_Trt))

# add end time to each treatment
roomStart = logger.extended |> group_by(Temp_Trt) %>%
  summarise(Room_temp_start = last(date_time))

params = params |> select(-Room_temp_start) |> 
  left_join(roomStart)

# fill_times is now computed per row of params
# each Temp_Trt gets its own independent time span
fill_df <- params %>%
  mutate(data = purrr::pmap(
    list(mu, sigma, Room_temp_start, Room_temp_end),
    \(mu, sigma, start, end) {
      fill_times <- seq(
        from = as.POSIXct(start),
        to   = as.POSIXct(end),
        by   = "5 mins"
      )
      tibble(
        date_time = fill_times,
        Temp = rnorm(length(fill_times), mean = mu, sd = sigma),
        data_type = "reconstructed"
      )
    }
  )) %>%
  tidyr::unnest(data) %>%
  select(date_time, Temp, Temp_Trt, data_type)


# Check mean and sd
fill_df |> group_by(Temp_Trt) |> 
  summarise(mean = mean(Temp), sd = sd(Temp))

# Final 
Exp1_temps <- logger.df |> bind_rows(logger.extended, fill_df) |> 
  mutate(study = 'OG')

ggplot(Exp1_temps) +
  geom_path(aes(x = date_time, y = Temp, col = Temp_Trt))


ggplot(Exp1_temps) +
  geom_path(aes(x = date_time, y = Temp, col = Temp_Trt)) + 
  xlim(as.POSIXct('2026-04-07'),as.POSIXct('2026-04-11'))

write_csv(Exp1_temps, 'Data/TemperatureTreatment_Exp1.csv')
