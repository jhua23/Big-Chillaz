# ================================================================
# extend_to_mu()
#
# Purpose:
#   Extend a temperature time series forward in time using a
#   physically based exponential relaxation model toward a target
#   equilibrium temperature (mu).
#
# Model:
#   dT/dt = k (mu - T)
#
#   Solution:
#     T(t+Δt) = mu - (mu - T(t)) * exp(-k * Δt)
#
# Key properties:
#   - Approaches mu asymptotically (no overshoot)
#   - Warming rate slows as temperature nears equilibrium
#   - More physically realistic than linear extrapolation
#
# Stopping rule:
#   Simulation stops when |T - mu| <= 0.1°C
#
# Inputs:
#   df   : data.frame with columns:
#            - date_time (POSIXct)
#            - Temp (numeric)
#            - mu (numeric target temperature; constant or varying)
#   step : time step in minutes for forward simulation
#
# Returns:
#   Extended data.frame including simulated future values
# ================================================================

extend_to_mu <- function(df, step = 5) {
  
  df <- df %>% arrange(date_time)

  trt <- df$Temp_Trt[1]   # capture group identity

  if (!"data_type" %in% names(df)) {
    df$data_type <- "real"
  }

  tail_n <- min(100, nrow(df))
  df_tail <- tail(df, tail_n)
  
  df_tail <- df_tail %>%
    mutate(delta = pmax(mu - Temp, 1e-6),
           log_delta = log(delta))
  
  fit <- lm(log_delta ~ as.numeric(date_time), data = df_tail)
  
  k <- -coef(fit)[2]
  
  if (is.na(k) || k <= 0) return(df)
  
  step_sec <- step * 60
  
  repeat {
    
    last_row <- df %>% slice(n())
    mu_val <- last_row$mu
    
    new_time <- last_row$date_time + lubridate::minutes(step)
    
    new_temp <- mu_val - (mu_val - last_row$Temp) * exp(-k * step_sec)
    
    df <- add_row(df,
                  date_time = new_time,
                  Temp = new_temp,
                  mu = mu_val,
                  Temp_Trt = trt,   # <-- KEY FIX
                  data_type = "reconstructed")
    
    if (abs(mu_val - new_temp) <= 0.1) break
    if (nrow(df) > 5000) break
  }
  
  df
}

# ================================================================
# estimate_k()
#
# Purpose:
#   Estimate the exponential relaxation constant (k) describing
#   how quickly temperature approaches equilibrium (mu).
#
# Model:
#   dT/dt = k (mu - T)
#
# Rearranged:
#   log(mu - T) = -k*t + C
#
# Inputs:
#   df : data.frame with columns:
#          - date_time
#          - Temp
#          - mu
#
# Returns:
#   Numeric value of k
# ================================================================

estimate_k <- function(df) {
  
  df <- df %>% arrange(date_time)
  
  tail_n <- min(100, nrow(df))
  df_tail <- tail(df, tail_n)
  
  df_tail <- df_tail %>%
    mutate(
      delta = pmax(mu - Temp, 1e-6),
      log_delta = log(delta)
    )
  
  fit <- lm(log_delta ~ as.numeric(date_time), data = df_tail)
  
  k <- -coef(fit)[2]
  
  if (is.na(k) || k <= 0) return(NA_real_)
  
  return(k)
}