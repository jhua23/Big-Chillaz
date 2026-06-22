library(mgcv)
library(pracma)

rate = read_csv('src/functions/b_americanus_eastern_states_digitized.csv')
# gam_fit <- gam(
#   rate ~ s(temperature_C, k = 5),
#   data = rate,
#   method = "REML"
# )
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
  temperature_C = seq(3, 32, by = 0.1))
newdat$pred <- predict(nls_fit, newdata = newdat)
# 
# # temperature distribution window min and max rate 
# predict(nls_fit, newdata = data.frame(
#   temperature_C = c(12,20)))
# 
# # Step 1: compute area under the curve in your window
# # Use your fitted NLS curve:
# window <- newdat[newdat$temperature_C >= 12 & newdat$temperature_C <= 20, ]
# auc <- trapz(window$temperature_C, window$pred)
# mean_perf_integrated <- auc / (max(window$temperature_C) - min(window$temperature_C))
# mean_perf_integrated
# 
# # Step 2: compute “mean temperature shortcut”
# mean_temp <- mean(c(12, 20))
# f_mean <- predict(nls_fit, newdata = data.frame(temperature_C = mean_temp))
# f_mean
# 
# # Comparison
# c(mean_of_function = mean_perf_integrated,
#   function_of_mean = f_mean)

################### Jensen's inequality fig ################### 
temps <- data.frame(temperature_C = seq(3, 32, by = 0.1))

mu <- 15.1
sigma <-  4.67 # or from your sd window

# ---- Define temperature probability distribution (Gaussian) ----
temps$weight <- dnorm(temps$temperature_C, mean = mu, sd = sigma)

# Normalize weights so the peak equals 1 (for plotting convenience)
# NOTE: this is NOT yet a probability distribution (not sum-to-1)
temps$weight <- temps$weight / max(temps$weight)

# ---- Define vertical scaling for visualizing the distribution ----
# These set the y-range of the shaded temperature "envelope"
y_min <- min(rate$rate)
y_max <- max(rate$rate)

# Lower bound of ribbon sits at baseline of response data
temps$y_low  <- y_min

# Upper bound scales the temperature distribution into response space
# (0.4 controls how tall the distribution appears in the plot)
temps$y_high <- y_min + temps$weight * (y_max - y_min) * 0.4


# ---- Key nonlinear evaluation point: function of the mean temperature ----
# This is the "shortcut" assumption: evaluate performance at mean temperature
f_mean_temp <- predict(nls_fit, newdata = data.frame(temperature_C = mu))

# ---- Evaluate full nonlinear response across temperature distribution ----
# Predict performance at every temperature in the distribution
temps$pred <- predict(nls_fit, newdata = temps)

# ---- Compute expected performance under temperature variability ----
# This is the correct ecological expectation: E[f(T)]
# It integrates nonlinear performance across the temperature distribution
E_f_T <- with(temps, sum(pred * weight) / sum(weight))

p.rate = ggplot() + 
  geom_ribbon(data = temps, aes(x = temperature_C, ymin = y_low, ymax = y_high), fill = "#90b1de", alpha = 0.5) + 
  geom_line(data = newdat, aes(x = temperature_C, y = pred), color = "black", linewidth = 1.2) + 
  geom_point(data = rate, aes(x = temperature_C, y = rate)) + 
  # Segments for rates 
  geom_segment(aes(x = 0, xend = mu,y = f_mean_temp, yend = f_mean_temp), linetype = 2, color = 'red2') +
  geom_segment(aes(x = 0, xend = mu,y = E_f_T, yend = E_f_T), linetype = 2, color = "#344b6b") +
  # Points 
  geom_point(aes(x = mu, y = f_mean_temp), fill = "red2", size = 3, shape = 21) + 
  geom_point(aes(x = mu, y = E_f_T), fill = "#344b6b", size = 3, shape = 21) + 
  annotate("text", x = 3, y = f_mean_temp, label = "f(mean T)", vjust = 1.4, color = "red2") + 
  annotate("text", x = 3, y = E_f_T, label = "E[f(T)]", vjust = -1, color = "#344b6b") + 
  ylab('Performance') +
  xlab('Temperature (°C)') +
  theme_bw(base_size = 9); p.rate

ggsave(plot = p.rate, 'figures/FigX_RateFunction.png', width = 3, height = 2.5, dpi = 500)

