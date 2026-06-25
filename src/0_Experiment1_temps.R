
# Read in data files from room loggers
loggerfiles = list.files('Data/RawLoggerData/Experiment1/', pattern = '.csv',full.names = TRUE)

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
      date_time = mdy_hm(date_time),
      Temp_Trt = names[i]
    ) %>%
    filter(!is.na(Temp)) 
})

# Bind list and crop times 
logger.df = bind_rows(logger.clean) |> 
  filter(date_time > as.POSIXct('2026-03-31 12:30:00')) |> 
  filter(date_time < as.POSIXct('2026-04-08 12:30:00'))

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
  sigma  = c(0.118, 0.168, 0.118, 0.168, 0.140, 0.140)
)

fill_times <- seq(from = as.POSIXct('2026-04-08 12:30:00'), by = "5 mins", length.out = 1152)

fill_df <- params %>%
  mutate(data = purrr::pmap(
    list(mu, sigma),
    \(mu, sigma) {
      tibble(
        date_time = fill_times,
        Temp    = rnorm(length(fill_times), mean = mu, sd = sigma)
      )
    }
  )) %>%
  tidyr::unnest(data) |> 
  select(date_time, Temp, Temp_Trt)

# Check mean and sd
fill_df |> group_by(Temp_Trt) |> 
  summarise(mean = mean(Temp), sd = sd(Temp))

# Final 
Exp1_temps <- bind_rows(logger.df, fill_df) |> 
  mutate(study = 'OG')

ggplot(Exp1_temps) +
  geom_path(aes(x = date_time, y = Temp, col = Temp_Trt))

write_csv(Exp1_temps, 'Data/TemperatureTreatment_Exp1.csv')
