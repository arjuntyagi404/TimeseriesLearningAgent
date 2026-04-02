prepare_prophet_df <- function(df) {

  prophet_df <- df %>%
    select(date, pollution, wnd_spd, temp, dew) %>%
    rename(
      ds = date,
      y  = pollution
    )

  return(prophet_df)
}

