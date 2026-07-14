# ================================================================
# extend_backward()
#
# Purpose:
#   Extend a time series backward by copying the earliest observed
#   temperature pattern and shifting it earlier in time.
#
# Inputs:
#   df           : data.frame with a date_time column
#   target_start : desired earlier start datetime
#   step         : timestep in minutes (default = 5)
#   bind         : if TRUE, append original data after backfill
#
# Returns:
#   Backfilled dataframe (or full combined dataframe)
# ================================================================

extend_backward <- function(df, target_start, step = 5, bind = TRUE) {

  df <- df %>% arrange(date_time)

  if (!"data_type" %in% names(df)) {
    df$data_type <- "real"
  }

  n_back <- as.numeric(
    difftime(min(df$date_time), target_start, units = "mins")
  ) / step

  n_back <- floor(n_back)

  backfill <- df %>%
    slice(1:n_back) %>%
    mutate(
      date_time = seq(
        from = target_start,
        by = paste(step, "min"),
        length.out = n()
      ),
      data_type = "reconstructed"
    )
  
  if (bind) {
    bind_rows(backfill, df)
  } else {
    backfill
  }
}