# For Experiment 3, on April 3, 2025, we generated two temperature regimes that
# differ in temperature Temp_Trtiability (Low Temp_Trtiability:  2.6°C; High Temp_Trtiability:
# 4.1°C and share an average nominal temperature of 16°C
# (Figure 1). Chorus Frogs were reared in these temperature regimes for eight
# days followed by room temperature (nominal: 21.5°C) until reaching the
# free-swimming tadpole stage (Gosner 25). Chorus Frog in the high Temp_Trtiability
# treatments reached Gosner 25 on April 14, 2025. Animals from the remaining
# treatments reached Gosner 25 on April 17, 2025.

# Read in logger data 
lil.temp.high = read_csv('Data/RawLoggerData/ChorusFrogHighVarabilityTemp_Pool_13Apr25.csv') |> 
  rename(date_time = 2, temp = 3) |> 
  select(date_time, temp) |> 
  mutate(date_time = mdy_hm(date_time, tz = "America/Chicago")) |> 
  mutate(Temp_Trt = '1H') |> 
  slice(-(1:5))

lil.temp.low = read_csv('Data/RawLoggerData/ChorusFrogLowVarabilityTemp_Pool_13Apr25.csv') |> 
  rename(date_time = 2, temp = 3) |> 
  select(date_time, temp) |> 
  mutate(date_time = mdy_hm(date_time, tz = "America/Chicago")) |> 
  mutate(Temp_Trt = '1L') |> 
  slice(-(1:5))


##### remove bad pocket data before April 11, extend times #####
lil.temp.high.fill <- lil.temp.high |> 
  filter(date_time < as.POSIXct("2025-04-11 12:03:00")) |> 
  bind_rows(
    tibble(
      date_time = seq(
        from = as.POSIXct("2025-04-11 12:03:00") + lubridate::minutes(5),
        to = as.POSIXct("2025-04-14 12:03:00"), by = "5 min"),
      temp = rnorm(
        n = length(seq(
          from = as.POSIXct("2025-04-11 12:03:00") + lubridate::minutes(5),
          to = as.POSIXct("2025-04-14 12:03:00"), by = "5 min")),
        mean = 19.8, sd = 0.168),
      Temp_Trt = "1H"))

lil.temp.low.fill <- lil.temp.low |> 
  filter(date_time < as.POSIXct("2025-04-11 12:03:00")) |> 
  bind_rows(
    tibble(
      date_time = seq(
        from = as.POSIXct("2025-04-11 12:03:00") + lubridate::minutes(5),
        to = as.POSIXct("2025-04-17 12:03:00"), by = "5 min"),
      temp = rnorm(
        n = length(seq(
          from = as.POSIXct("2025-04-11 12:03:00") + lubridate::minutes(5),
          to = as.POSIXct("2025-04-17 12:03:00"), by = "5 min")),
        mean = 19.8, sd = 0.168),
      Temp_Trt = "1L"))

# Join the two datasets 
Exp3_temps = lil.temp.high.fill |> bind_rows(lil.temp.low.fill) |> 
  mutate(study = 'microcosm') |> 
  rename(date_time = date_time, 
         Temp = temp)

ggplot(Exp3_temps) +
  geom_path(aes(x = date_time, y = Temp, col = Temp_Trt)) +
  geom_vline(aes(xintercept = as.POSIXct('2025-04-11 12:00'))) +
  geom_vline(aes(xintercept = as.POSIXct('2025-04-14 12:00')), linetype = 2) +
  geom_vline(aes(xintercept = as.POSIXct('2025-04-17 12:00')), linetype = 2) +
  annotate("text", x = as.POSIXct("2025-04-14 12:00"), y = 15,
           label = "High Temp_Trt Stopped", angle = 90, vjust = -0.5) +
  annotate("text", x = as.POSIXct("2025-04-17 12:00"), y = 15,
           label = "Low Temp_Trt Stopped", angle = 90, vjust = -0.5) +
  labs(title = 'Lil chillaz temperature loggers') +
  xlim(as.POSIXct('2025-04-03 12:00'), as.POSIXct('2025-04-17 12:00')) +
  xlab('2025')

##### calculate mean temp and SD #####
Exp3_temps |> 
  # filter(date_time < as.POSIXct('2025-04-11 12:00')) |> 
  group_by(Temp_Trt) |> 
  summarise(meantemp = mean(Temp, na.rm = T),
            sdtemp = sd(Temp, na.rm = T))

##### Do the same for Experiment 1 temperatures #####
write_csv(Exp3_temps, 'Data/TemperatureTreatment_Exp3.csv')
