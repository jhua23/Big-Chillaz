
# Read in data files from room loggers
loggerfiles = list.files('Data/RawLoggerData/RoomTempLoggers/', pattern = '.csv',full.names = TRUE)

logger.list <- lapply(loggerfiles, readr::read_csv)
names = c('Back','Back','Middle','Middle','Front','Front')

logger.clean <- lapply(seq_along(logger.list), function(i) {
  logger.list[[i]] %>%
    select(2, 3) %>%
    rename(
      date_time = 1,
      temp_C = 2
    ) %>%
    mutate(
      date_time = mdy_hm(date_time),
      logger = names[i]
    ) %>%
    filter(!is.na(temp_C)) |> 
    slice(50:(n() - 10))
})

# Bind list
logger.df = bind_rows(logger.clean)

ggplot(logger.df) +
  geom_path(aes(x = date_time, y = temp_C, col = logger, group = logger))

mean(logger.df$temp_C)
logger.df |> group_by(logger) |> 
  summarise(mean = mean(temp_C), sd = sd(temp_C))

logger.df |> #group_by(logger) |> 
  summarise(mean = mean(temp_C), sd = sd(temp_C))

