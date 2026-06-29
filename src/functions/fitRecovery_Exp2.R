extend_to_mu_withk <- function(df, k, step = 5, tol = 0.1) {
  
  df <- df %>% arrange(date_time)
  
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
      mu = mu_val
    )
    
    # stop when within tolerance of mu
    if (abs(mu_val - new_temp) <= tol) break
    
    # safety guard
    if (nrow(df) > 5000) break
  }
  
  df
}
