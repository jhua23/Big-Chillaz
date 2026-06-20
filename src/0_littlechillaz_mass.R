######## Loads little chillaz mass data ##########
# 4/30
# 5/15
# 5/26

ls = list.files('~/Downloads/datasheet_photos/takedown/', pattern = '.csv', 
                full.names = TRUE) [1:7]

lil.mass.list = list()

lil.mass.list <- map(ls, function(f){
  # extract "5.15" from filename
  date_txt <- str_extract(basename(f), "^\\d+\\.\\d+")
  # convert to proper Date
  date_val <- as.Date(
    paste0("2026-", gsub("\\.", "-", date_txt)),
    format = "%Y-%m-%d"
  )
  read_csv(f) |>
    mutate(date = date_val) |> 
    mutate(
      Replicate_1 = as.numeric(Replicate_1)
    ) |>
    filter(!is.na(Replicate_1))
})

lil.mass = bind_rows(lil.mass.list) |> 
  rename(Bucket_location = 1, Replicate = 2, date_mass = date) |> 
  arrange(Bucket_location) 
write_csv(lil.mass, '~/Downloads/datasheet_photos/takedown/lilchillaz_mass.csv')

lil.mass = lil.mass |> 
  left_join(lc |> filter(destructive_sample == 1))

check.end = lil.mass |> group_by(Bucket_location) |> 
  summarise(n = n(), ending_density = first(ending_density))

################# Plots ##################
ggplot(lil.mass |> filter(Temp_variability_trt %in% c('High','Low'))) +
  geom_boxplot(aes(x = day_since_start, y = Mass, 
                   fill = Temp_variability_trt,
                   group = interaction(day_since_start, Temp_variability_trt))) +
  scale_fill_manual(values = c('#a6441e', 'lightblue3')) +
  facet_wrap(~NaCl)

lil.mass |> filter(Temp_variability_trt %in% c('High','Low')) |> 
  ggplot() +
  geom_jitter(aes(x = day_since_start, y = periphyton_mass_mg, 
                 fill = Temp_variability_trt, size = Mass), 
              width = 5, shape = 21, stroke = 0.2) +
  scale_fill_manual(values =  c('#a6441e', 'lightblue3')) +
  facet_wrap(~NaCl)

a = lil.mass |> filter(Temp_variability_trt %in% c('High','Low')) |> 
  select(Bucket_location, Mass, Temp_variability_trt, NaCl, day_since_start,
         Chl_ug.l, ending_density, periphyton_mass_mg)

a_sum = a |> 
  group_by(Bucket_location, Temp_variability_trt) |> 
  summarise_all(mean, na.rm = T)

ggplot(a_sum |> filter(Temp_variability_trt %in% c('High','Low'))) +
  geom_point(aes(x = Mass, y = periphyton_mass_mg, col = Temp_variability_trt)) +
  scale_color_manual(values = c('#a6441e', 'lightblue3')) +
  facet_wrap(~NaCl)

ggplot(a_sum |> filter(Temp_variability_trt %in% c('High','Low'))) +
  geom_jitter(aes(x = day_since_start, y = periphyton_mass_mg, 
                  fill = Temp_variability_trt, size = Mass), 
              width = 1, shape = 21, stroke = 0.2) +
  scale_fill_manual(values =  c('#a6441e', 'lightblue3')) +
  facet_wrap(~NaCl)



ggplot(a_sum) +
  geom_jitter(aes(x = day_since_start, y = periphyton_mass_mg, 
                 size = Mass, 
                 fill = Temp_variability_trt),
                 # fill = as.factor(NaCl)),
             width = 3, shape = 21, stroke = 0.2) +
  scale_fill_manual(values = c('lightblue4', 'gold3'))

