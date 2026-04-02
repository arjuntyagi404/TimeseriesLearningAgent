# =====================================================
# 11_prophet_eval.r
# Evaluates prophet model using make_future_dataframe
# =====================================================

evaluate_prophet <- function(model, test_df) {

  horizon <- nrow(test_df)

  # make_future_dataframe produces nrow(history) + horizon rows
  future_df <- make_future_dataframe(model, periods = horizon, freq = "day")

  n_future <- nrow(future_df)
  n_train  <- n_future - horizon

  # Build regressor vectors to match future_df exactly:
  # first n_train rows = training history, last horizon rows = test values
  future_df$wnd_spd <- c(model$history$wnd_spd[1:n_train], test_df$wnd_spd)
  future_df$temp    <- c(model$history$temp[1:n_train],    test_df$temp)
  future_df$dew     <- c(model$history$dew[1:n_train],     test_df$dew)

  fc      <- predict(model, future_df)
  fc_test <- tail(fc, horizon)

  results <- data.frame(
    ds        = as.Date(fc_test$ds),
    actual    = test_df$y,
    predicted = fc_test$yhat
  )

  accuracy <- data.frame(
    RMSE = sqrt(mean((results$actual - results$predicted)^2)),
    MAE  = mean(abs(results$actual  - results$predicted))
  )

  return(list(forecast = results, accuracy = accuracy))
}