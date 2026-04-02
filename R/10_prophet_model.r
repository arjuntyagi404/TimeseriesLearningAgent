library(prophet)

train_prophet <- function(train_df) {

  m <- prophet(
    yearly.seasonality = TRUE,
    weekly.seasonality = TRUE,
    daily.seasonality  = FALSE
  )

  # External regressors
  m <- add_regressor(m, "wnd_spd")
  m <- add_regressor(m, "temp")
  m <- add_regressor(m, "dew")

  m <- fit.prophet(m, train_df)

  return(m)
}
