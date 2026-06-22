sf = read_csv('Data/Big ChillazOG_SaltFlush.csv') |> 
  mutate(death = if_else(Status == 1, Dead_Day, as.Date('2026-05-05'))) |> 
  left_join(Temp_Trt_rate)


ggplot(sf) +
  geom_boxplot(aes(x = Temp_Trt, y = TTD, fill = sdtemp), linewidth = 0.3) +
  xlab('Temp Treatment') +
  ylab('TTD') +
  scale_fill_gradientn(colours = c("#fcbba1", "#fc9272", "#fb6a4a", "#de2d26", "#a50f15","#421401"), 
                       limits = c(2,9), name = 'Temp SD') +
  facet_wrap(~NaCl,
             labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  theme_bw(base_size = 9)


p.mass = ggplot(sf) +
  geom_boxplot(aes(x = Temp_Trt, y = Mass_g, fill = sdtemp), linewidth = 0.3) +
  xlab('Temp Treatment') +
  ylab('Mass (g)') +
  scale_fill_gradientn(colours = c("#fcbba1", "#fc9272", "#fb6a4a", "#de2d26", "#a50f15","#421401"), 
                         limits = c(2,9), name = 'Temp SD') +
  facet_wrap(~NaCl,
             labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  theme_bw(base_size = 9)


p.stage = ggplot(sf) +
  geom_boxplot(aes(x = Temp_Trt, y = Stage, fill = sdtemp), linewidth = 0.3) +
  xlab('Temp Treatment') +
  ylab('Stage') +
  scale_fill_gradientn(colours = c("#fcbba1", "#fc9272", "#fb6a4a", "#de2d26", "#a50f15","#421401"), 
                       limits = c(2,9), name = 'Temp SD') +
  facet_wrap(~NaCl,
             labeller = label_bquote(NaCl == .(NaCl) ~ g~L^{-1})) +
  theme_bw(base_size = 9)

p.mass / p.stage +
  plot_layout(guides = 'collect')

ggsave('figures/Fig6_saltflush.png', width = 6.5, height = 4, dpi = 500)

