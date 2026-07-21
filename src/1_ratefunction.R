library(mgcv)
library(pracma)
library(tidyverse)

################### NLS from frog data ################### 
# rate = read_csv('src/functions/b_americanus_eastern_states_digitized.csv')
# # Fit a logistic curve with nonlinear regression
# # For a classic thermal performance curve that saturates:
# nls_fit <- nls(
#   rate ~ Asym / (1 + exp(-(temperature_C - xmid) / scal)),
#   data = rate,
#   start = list(
#     Asym = max(rate$rate),
#     xmid = mean(rate$temperature_C),
#     scal = 2
#   )
# )
# 
# newdat <- data.frame(
#   temperature_C = seq(0, 32, by = 0.1))
# newdat$pred <- predict(nls_fit, newdata = newdat)

################### Universal performance curve ###################
# https://www.pnas.org/doi/10.1073/pnas.2513099122
# https://github.com/AndrewLJackson/UTPC-paper

# Define UTPC model parameters
T_opt <- 30
T_c   <- 35
Y_opt <- 1  # Scaled to peak at 1

# Define temperature range starting at 0°C up to 40°C
temp_seq <- seq(0, 40, by = 0.1)

# Define the UTPC function
utpc_model <- function(Temp, T_opt, T_c, Y_opt = 1) {
  # Delta represents the difference between Tc and Topt
  Delta <- T_c - T_opt
  # Rescaled dimensionless temperature
  x <- (Temp - T_opt) / Delta
  # Calculate performance
  perf <- Y_opt * (1 - x) * exp(x)
  # Set performance to 0 for temperatures at or above Tc (where x >= 1)
  perf[Temp >= T_c] <- 0
  return(perf)
}


# Create a data frame for plotting
utpc_plot <- data.frame(
  Temperature = temp_seq,
  Performance = utpc_model(temp_seq, T_opt, T_c, Y_opt)
)

# Plot the UTPC curve
ggplot(utpc_plot, aes(x = Temperature, y = Performance)) +
  geom_line(color = "firebrick", linewidth = 1.2) +
  scale_y_continuous(limits = c(0, 1.05), breaks = seq(0, 1, 0.2), expand = c(0, 0)) +
  scale_x_continuous(limits = c(0, 40), breaks = seq(0, 40, 5), expand = c(0, 0)) +
  labs(title = "Universal Thermal Performance Curve (UTPC)",
    subtitle = expression(paste(T[opt], " = 25°C, ", T[c], " = 35°C")),
    x = "Temperature (°C)",
    y = "Performance (scaled 0 to 1)") +
  theme_bw(base_size = 11) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5, color = "gray30"))
################### ################### ################### ################### 


################### Normal distribution plot ###########
mu <- 15
sigma <- 4.67

df <- data.frame(x = seq(mu - 4*sigma, mu + 4*sigma, length.out = 500))
df$y <- dnorm(df$x, mean = mu, sd = sigma)

ggplot(df, aes(x = x, y = y)) +
  geom_line(linewidth = 1) +
  theme_bw(base_size = 10) +
  xlab("Temperature (°C)") +
  ylab("Probability Density")


################### Jensen's inequality fig ################### 
# ---- Define vertical scaling for visualizing the distribution ----
# These set the y-range of the shaded temperature "envelope"
y_min <- 0.05
y_max <- 1

temps <- data.frame(temperature_C = seq(0, 32, by = 0.1))

mu <- 15 
sigma <-  4.45 # mean and SD
sigma2 <-  6.81 # mean and SD

# ---- Function of the mean temperature ----
# Evaluate performance at mean temperature
# f_mean_temp <- predict(nls_fit, newdata = data.frame(temperature_C = mu))
f_mean_temp <- utpc_model(mu, T_opt = 30, T_c = 35, Y_opt = 1)

# ---- Compute expected performance under temperature variability ----
getETF <- function(mu, sd) {
  # ---- Define temperature probability distribution (Gaussian) ----
  temps$weight <- dnorm(temps$temperature_C, mean = mu, sd = sd)
  # Normalize weights so the peak equals 1 (for plotting convenience)
  temps$weight <- temps$weight / max(temps$weight)
  # Lower bound of ribbon sits at baseline of response data
  temps$y_low  <- y_min
  # Upper bound scales the temperature distribution into response space
  # (0.4 controls how tall the distribution appears in the plot)
  temps$y_high <- y_min + temps$weight * (y_max - y_min) * 0.5
  # ---- Evaluate full nonlinear response across temperature distribution ----
  # Predict performance at every temperature in the distribution
  # temps$pred <- predict(nls_fit, newdata = temps)
  temps$pred <- utpc_model(temps$temperature_C, T_opt = 30, T_c = 35, Y_opt = 1)
  return(temps)
}

getETF <- function(mu, sd) {
  
  # Gaussian probability density
  temps$weight <- dnorm(temps$temperature_C, mean = mu, sd = sd)
  
  # Scale relative to a reference SD (or just use raw density)
  # optional: normalize to a fixed reference so widths compare nicely
  ref_peak <- 0.15
  temps$weight <- temps$weight / ref_peak
  
  # Plot bounds
  temps$y_low  <- y_min
  temps$y_high <- y_min + temps$weight * (y_max - y_min) 
  
  # Performance curve
  temps$pred <- utpc_model(
    temps$temperature_C,
    T_opt = 30,
    T_c = 35,
    Y_opt = 1
  )
  
  return(temps)
}
temps1 = getETF(mu, sigma)
temps2 = getETF(mu, sigma2)

# Correct ecological expectation: E[f(T)]
# Integrates nonlinear performance across the temperature distribution
E_f_T_1 <- with(temps1, sum(pred * weight) / sum(weight))
E_f_T_2 <- with(temps2, sum(pred * weight) / sum(weight))

p.rate = ggplot() + 
  
  geom_vline(aes(xintercept = 30), linetype = 2, linewidth = 0.3) +
  geom_ribbon(data = temps2, aes(x = temperature_C, ymin = y_low, ymax = y_high), color = 'black', fill = "#586f8a", alpha = 0.5) +
  geom_ribbon(data = temps1, aes(x = temperature_C, ymin = y_low, ymax = y_high), color = 'black', fill = "#81a2c9", alpha = 0.5) +
  
  geom_line(data = utpc_plot, aes(x = Temperature, y = Performance), color = "gold", linewidth = 1.2) + 
  geom_line(data = utpc_plot |> filter(Temperature >=30), 
      aes(x = Temperature, y = Performance), color = "firebrick", linewidth = 1.2) + 
  # geom_line(data = newdat, aes(x = temperature_C, y = pred), color = "black", linewidth = 1.2) + 
  # geom_point(data = rate, aes(x = temperature_C, y = rate)) + 
  
  # Segments for rates 
  geom_segment(aes(x = mu, xend = mu, y = 0.05, yend = f_mean_temp), linetype = 2, color = 'red2') +
  geom_segment(aes(x = 0, xend = mu, y = E_f_T_2, yend = E_f_T_2), linetype = 2, color = "#586f8a") +
  geom_segment(aes(x = 0, xend = mu, y = E_f_T_1, yend = E_f_T_1), linetype = 2, color = "#81a2c9") +
  # Points 
  geom_point(aes(x = mu, y = f_mean_temp), fill = "red2", size = 3, shape = 21) + 
  geom_point(aes(x = mu, y = E_f_T_1), fill = "#81a2c9", size = 3, shape = 21) + 
  geom_point(aes(x = mu, y = E_f_T_2), fill = "#586f8a", size = 3, shape = 21) + 
  
  annotate("text", x = 15, y = 0.05, label = "f(mean T)", vjust = 1.4, color = "red2", size = 3) + 
  # annotate("text", x = 3, y = f_mean_temp, label = "f(mean T)", vjust = 1.4, color = "red2") + 
  annotate("text", x = 2, y = E_f_T_1, label = "E[f(T)]", vjust = 1.4, color = "#81a2c9", size = 3) + 
  annotate("text", x = 2, y = E_f_T_2, label = "E[f(T)]", vjust = -0.8, color = "#586f8a", size = 3) + 
  
  scale_y_continuous(breaks = c(0,1)) +
  ylab('Performance') +
  xlab('Temperature (°C)') +
  theme_bw(base_size = 9); p.rate

ggsave(plot = p.rate, filename = 'figures/Fig1_rateplot.png', width = 3.25, height = 2.5, dpi = 500)

