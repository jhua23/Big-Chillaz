source('src/functions/extendBackward.R')
source('src/functions/fitRecovery_Exp2.R')
usek = 6.250334e-05 #(from exp1 means of 14L baths)

# For Experiment 3, on April 3, 2025, we generated two temperature regimes
# treatments reached Gosner 25 on April 14, 2025. Animals from the remaining
# treatments reached Gosner 25 on April 17, 2025.
# Read in timeline file
timeline = read_csv('Data/RawLoggerData/Logger_Timeline.csv', skip = 1) |> 
  filter(Experiment == 'Experiment 3') |> 
  mutate(across(where(is.POSIXct),
                ~ force_tz(.x, tzone = "America/Chicago")))

# Read in logger data 
readexp3 <- function(filename, Trt) {
  read_csv(filename) |> 
  rename(date_time = 2, Temp = 3) |> 
  select(date_time, Temp) |> 
  mutate(date_time = mdy_hm(date_time, tz = "America/Chicago")) |> 
  mutate(Temp_Trt = Trt) |> 
  slice(-(1:5)) |> 
  left_join(timeline |> select(Temp_Trt:Temp_pool_end, Room_temp_end)) |> 
  filter(date_time >= Temp_pool_start & date_time <= Temp_pool_end)
}

lil.temp.high = readexp3('Data/RawLoggerData/Experiment3/ChorusFrogHighVarabilityTemp_Pool_13Apr25.csv', 
                         Trt = '3H') 

lil.temp.low = readexp3('Data/RawLoggerData/Experiment3/ChorusFrogLowVarabilityTemp_Pool_13Apr25.csv', 
                        Trt = '3L')

# Extend backward to start time (use function)

# start with extending the high treatment back to 10deg
lil.temp.high.extended <- extend_backward(
  lil.temp.high, target_start = timeline$Temp_pool_start[1])
high_backfill = extend_back_to_mu_withk(
  lil.temp.high.extended, mu = 10, k = usek)

lil.temp.low.extended <- extend_backward(
  lil.temp.low, target_start = timeline$Temp_pool_start[2])

backfill.3L <- extend_backward(
  lil.temp.low.extended,
  target_start = as_datetime("2025-04-02 16:00:00 CDT"),
  bind = FALSE)

backfill.3H = backfill.3L |> filter(date_time < high_backfill$date_time[1]) |> 
  mutate(Temp_Trt = '3H')

# Extend backward to 4/2/2025 16:00:00- need to simulate 10C

logger.df = backfill.3H  |> bind_rows(high_backfill) |> 
  bind_rows(backfill.3L) |> 
  bind_rows(lil.temp.low.extended)

ggplot(logger.df) +
  geom_path(aes(x = date_time, y = Temp, col = Temp_Trt)) +
  scale_y_continuous(minor_breaks = seq(5:25))

# Room temps 
params <- tibble(
  Temp_Trt = c("3H", "3L"),
  mu     = c(19.8, 19.8),
  sigma  = c(0.168, 0.168)) |> 
  left_join(timeline |> select(Temp_Trt, Temp_pool_start, Temp_pool_end,
                               Room_temp_start, Room_temp_end))

# Ramp temps
logger.ramp = logger.df |> 
  filter(date_time == Temp_pool_end) |> 
  left_join(params)

# Fit temp ramp up to room temp (source function)
logger.extended <- logger.ramp %>%
  group_split(Temp_Trt) %>%
  purrr::map_dfr(~ extend_to_mu_withk(.x, k = usek)) # k is taken from experiment 1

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
Exp3_temps <- logger.df |> bind_rows(logger.extended, fill_df) |> 
  mutate(study = 'microcosm')

# Check mean and sd
Exp3_temps |> group_by(Temp_Trt) |> 
  summarise(mean = mean(Temp), sd = sd(Temp))

ggplot(Exp3_temps) +
  geom_path(aes(x = date_time, y = Temp, col = Temp_Trt)) +
  facet_wrap(~Temp_Trt)

##### Do the same for Experiment 1 temperatures #####
write_csv(Exp3_temps, 'Data/TemperatureTreatment_Exp3.csv')
