
# Load little chillaz data
lc = read_csv('Data/LilChillaz_Microcosms_Water_quality_Phyto_Periphyton_Tadpole.csv')
names(lc)

ggplot(lc) +
  geom_boxplot(aes(x = NaCl, y = Chl_ug.l, group = NaCl))
ggplot(lc) +
  geom_boxplot(aes(x = Temp_variability_trt, y = `tadpole _survival`, group = Temp_variability_trt)) +
  facet_wrap(~NaCl)

ggplot(lc) +
  geom_boxplot(aes(x = Temp_variability_trt, y = Chl_ug.l, group = Temp_variability_trt)) +
  facet_wrap(~NaCl)
ggplot(lc) +
  geom_boxplot(aes(x = Temp_variability_trt, y = periphyton_mass_mg, group = Temp_variability_trt)) +
  facet_wrap(~NaCl)



ggplot(lc) +
  geom_point(aes(x = day_since_start, y = `tadpole _survival`, col = Temp_variability_trt)) +
  facet_wrap(~NaCl)

ggplot(lc) +
  geom_jitter(aes(x = day_since_start, y = periphyton_mass_mg, col = Temp_variability_trt), width = 2) +
  facet_wrap(~NaCl)

lc |> 
  # filter(day_since_start <= 20) |> 
  ggplot() +
  geom_point(aes(x = periphyton_mass_mg, y = Chl_ug.l, col = Temp_variability_trt))+
  facet_wrap(~NaCl)


ggplot(lc) +
  geom_smooth(aes(x = day_since_start, y = Chl_ug.l, col = Temp_variability_trt)) +
  geom_point(aes(x = day_since_start, y = Chl_ug.l, col = Temp_variability_trt)) +
  facet_wrap(~NaCl)

ggplot(lc) +
  geom_smooth(aes(x = day_since_start, y = pH, col = Temp_variability_trt)) +
  geom_point(aes(x = day_since_start, y = pH, col = Temp_variability_trt)) +
  facet_wrap(~NaCl)
