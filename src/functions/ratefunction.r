library(mgcv)

rate = read_csv('src/functions/b_americanus_eastern_states_digitized.csv')
gam_fit <- gam(
  rate ~ s(temperature_C, k = 5),
  data = rate,
  method = "REML"
)
# Fit a logistic curve with nonlinear regression
# For a classic thermal performance curve that saturates:
nls_fit <- nls(
  rate ~ Asym / (1 + exp(-(temperature_C - xmid) / scal)),
  data = rate,
  start = list(
    Asym = max(rate$rate),
    xmid = mean(rate$temperature_C),
    scal = 2
  )
)

newdat <- data.frame(
  temperature_C = seq(3, 32, length.out = 200))
newdat$pred <- predict(nls_fit, newdata = newdat)

ggplot(rate) +
  geom_point(aes(x = temperature_C, y = rate)) +
  geom_line(data = newdat, aes(x = temperature_C, y = pred), linewidth = 1, col = 'blue')




