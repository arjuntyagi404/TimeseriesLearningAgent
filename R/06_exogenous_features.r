exogenous_regressors <- function(train_df, test_df, h = 14) {

  xreg_train <- as.matrix(
    train_df %>%
      select(
        rem_lag1, rem_lag7, rem_lag14,
        rem_lag30, rem_lag60, rem_lag365,
        wind_lag1, temp_lag1, dew_lag1
      )
  )

  xreg_test <- as.matrix(
    test_df[1:h, ] |>     
      select(
        rem_lag1, rem_lag7, rem_lag14,
        rem_lag30, rem_lag60, rem_lag365,
        wind_lag1, temp_lag1, dew_lag1
      )
  )

  stopifnot(
    nrow(xreg_train) == nrow(train_df),
    nrow(xreg_test) == h
  )

  return(list(
    xreg_train = xreg_train,
    xreg_test  = xreg_test
  ))
}
