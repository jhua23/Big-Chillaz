# ================================================================
# extend_to_mu_withk()
#
# Purpose:
#   Extend a temperature time series forward in time using a
#   discrete-time exponential relaxation model toward a target
#   equilibrium temperature (mu), with a specified rate constant k.
#
# Model:
#   dT/dt = k (mu - T)
#
#   Discrete solution over time step Δt:
#     T(t+Δt) = mu - (mu - T(t)) * exp(-k * Δt)
#
# Key properties:
#   - Temperature relaxes exponentially toward mu
#   - No overshoot; monotonic convergence (given constant mu)
#   - Cooling/heating rate decreases as T approaches equilibrium
#   - Physically based alternative to linear extrapolation
#
# Time stepping:
#   - Forward simulation proceeds in fixed increments of `step` minutes
#   - Each iteration appends a new time point and updated temperature
#
# Stopping rule:
#   Simulation stops when |mu - T| <= tol (default 0.1°C)
#
# Safety guard:
#   Simulation halts if the number of rows exceeds 5000 to prevent
#   infinite loops in unstable parameter configurations
#
# Inputs:
#   df   : data.frame with columns:
#            - date_time (POSIXct)
#            - Temp (numeric)
#            - mu (numeric target equilibrium temperature)
#            - Temp_Trt (optional grouping variable carried forward)
#   k    : rate constant controlling speed of relaxation
#   step : time step in minutes for forward integration (default = 5)
#   tol  : convergence tolerance for stopping condition (default = 0.1)
#
# Returns:
#   Extended data.frame including simulated future time steps and
#   temperatures approaching mu
# ================================================================

extend_to_mu_withk <- function(df, k, step = 5, tol = 0.1) {

  df <- df %>% arrange(date_time)

  if (!"data_type" %in% names(df)) {
    df$data_type <- "real"
  }

  step_sec <- step * 60
  
  repeat {
    
    last_row <- df %>% slice_tail(n = 1)
    
    new_time <- last_row$date_time + lubridate::minutes(step)
    
    mu_val <- last_row$mu
    
    new_temp <- mu_val - (mu_val - last_row$Temp) * exp(-k * step_sec)
    
    df <- add_row(
      df,
      date_time = new_time,
      Temp = new_temp,
      Temp_Trt = last_row$Temp_Trt,
      mu = mu_val,
      data_type = "reconstructed"
    )
    
    # stop when within tolerance of mu
    if (abs(mu_val - new_temp) <= tol) break
    
    # safety guard
    if (nrow(df) > 5000) break
  }
  
  df
}



extend_back_to_mu_withk <- function(df, mu, k, step = 5, tol = 0.1) {

  df <- df %>% arrange(date_time)

  if (!"data_type" %in% names(df)) {
    df$data_type <- "real"
  }

  step_sec <- step * 60
  
  repeat {
    
    first_row <- df %>% slice_head(n = 1)
    
    new_time <- first_row$date_time - lubridate::minutes(step)
    
    # ✔ stable backward reconstruction
    new_temp <- mu + (first_row$Temp - mu) * exp(-k * step_sec)
    
    new_row <- tibble(
      date_time = new_time,
      Temp = new_temp,
      Temp_Trt = first_row$Temp_Trt,
      data_type = "reconstructed"
    )
    
    df <- bind_rows(new_row, df)
    
    # stop condition
    if (abs(mu - new_temp) <= tol) break
    
    if (nrow(df) > 5000) break
  }
  
  df
}