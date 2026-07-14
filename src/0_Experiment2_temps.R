library(tidyverse)
library(purrr)
library(nls2)
source('src/functions/fitRecovery_Exp2.R')

# Read in data files from room loggers
loggerfiles = list.files('Data/RawLoggerData/Experiment2/', pattern = '.csv',full.names = TRUE)
# Read in timeline file
timeline = read_csv('Data/RawLoggerData/Logger_Timeline.csv', skip = 1) |> 
  filter(Experiment == 'Experiment 2') |> 
  mutate(across(where(is.POSIXct),
                ~ force_tz(.x, tzone = "America/Chicago")))

# read files 
logger.list <- lapply(loggerfiles, readr::read_csv)[1:11]
names = c('X12','A12','B12','A18','B18','A24','B24','A5','B5','A8','B8')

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
  filter(date_time <= Temp_pool_end) |>
  mutate(data_type = "real")

ggplot(logger.df) +
  geom_path(aes(x = date_time, y = Temp, col = Temp_Trt, group = Temp_Trt))  +
  geom_hline(aes(yintercept = 17.2))

### Fit k, we need this for warming 
temp.change = logger.df |> 
  filter(date_time >= as.POSIXct('2026-04-20 13:30:00', tz = 'America/Chicago') &
           date_time <= as.POSIXct('2026-04-20 19:00:00', tz = 'America/Chicago'))
ggplot(temp.change) +
  geom_path(aes(x = date_time, y = Temp, col = Temp_Trt))

df_fit <- temp.change %>%
  filter(Temp_Trt == "B24") %>%
  mutate(
    t = as.numeric(difftime(date_time, first(date_time), units = "secs")),
    log_delta = log(22.5 - Temp))
fit <- lm(log_delta ~ t, data = df_fit)
usek <- -coef(fit)[2]


# Get parameters for room temperature
# logger  mean    sd
# 1 Back    20.4 0.118 (X12, B5, B12)
# 2 Front   19.8 0.168 (A5, A8, A12, A18, A24, B8)
# 3 Middle  20.1 0.140 (B18, B24)

params <- tibble(
  Temp_Trt = c("X12","A12","B12","A18","B18","A24","B24","A5","B5","A8","B8"), 
  mu = c(20.4,19.8,20.4,19.8,20.1,19.8,20.1,19.8,20.4,19.8,19.8), 
  sigma = c(0.118,0.168,0.118,0.168,0.140,0.168,0.140,0.168,0.118,0.168,0.168)) |> 
  left_join(timeline |> select(Temp_Trt, Room_temp_start, Room_temp_end))


# Ramp temps
logger.ramp = logger.df |> 
  filter(date_time == Temp_pool_end) |> 
  left_join(params)

# Fit temp ramp up to room temp (source function)
logger.extended <- logger.ramp %>%
  group_split(Temp_Trt) %>%
  purrr::map_dfr(~ extend_to_mu_withk(.x, k = usek))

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
Exp2_temps <- logger.df |> bind_rows(logger.extended, fill_df) |> 
  mutate(study = 'remix')

ggplot(Exp2_temps) +
  geom_path(aes(x = date_time, y = Temp, col = Temp_Trt)) +
  facet_wrap(~Temp_Trt)

write_csv(Exp2_temps, 'Data/TemperatureTreatment_Exp2.csv')
