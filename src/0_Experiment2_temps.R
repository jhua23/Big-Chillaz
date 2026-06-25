
# Read in data files from room loggers
loggerfiles = list.files('Data/RawLoggerData/Experiment2/', pattern = '.csv',full.names = TRUE)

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
      date_time = mdy_hm(date_time),
      Temp_Trt = names[i]
    ) %>%
    filter(!is.na(Temp)) 
})

# Bind list and crop times 
logger.df = bind_rows(logger.clean) |> 
  filter(date_time > as.POSIXct('2026-04-16 13:09:00')) |> 
  filter(date_time < as.POSIXct('2026-04-23 13:09:00'))

ggplot(logger.df) +
  geom_path(aes(x = date_time, y = Temp, col = Temp_Trt, group = Temp_Trt))

# Get parameters for room temperature
# logger  mean    sd
# 1 Back    20.4 0.118 (X12, B5, B12)
# 2 Front   19.8 0.168 (A5, A8, A12, A18, A24, B8)
# 3 Middle  20.1 0.140 (B18, B24)

params <- tibble(
  Temp_Trt = c("X12","A12","B12","A18","B18","A24","B24","A5","B5","A8","B8"), 
  mu = c(20.4,19.8,20.4,19.8,20.1,19.8,20.1,19.8,20.4,19.8,19.8), 
  sigma = c(0.118,0.168,0.118,0.168,0.140,0.168,0.140,0.168,0.118,0.168,0.168))

fill_times <- seq(from = as.POSIXct('2026-04-23 13:09:00'), by = "5 mins", length.out = 1728)
#Add in 3 days  to 18 and 24
time_seq.24 <- seq(from = as.POSIXct('2026-04-23 13:09:00'), by = "5 mins", length.out = 864)
"2026-04-26 13:04:00"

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
  select(date_time, Temp, Temp_Trt) |> 
  filter(
    Temp_Trt %in% c("A18","B18","A24","B24") &
      date_time <= as.POSIXct("2026-04-26 13:04:00") |
      !(Temp_Trt %in% c("A18","B18","A24","B24"))
  )

# Check mean and sd
fill_df |> group_by(Temp_Trt) |> 
  summarise(mean = mean(Temp), sd = sd(Temp))

# Final 
Exp2_temps <- bind_rows(logger.df, fill_df) |> 
  mutate(study = 'remix')

ggplot(Exp2_temps) +
  geom_path(aes(x = date_time, y = Temp, col = Temp_Trt)) +
  facet_wrap(~Temp_Trt)

write_csv(Exp2_temps, 'Data/TemperatureTreatment_Exp2.csv')
