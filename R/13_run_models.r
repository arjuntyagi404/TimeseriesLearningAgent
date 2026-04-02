# =====================================================
# 13_run_models.r
# Unified runner for Prophet and ARIMAX
# Returns: list(forecast df, accuracy df, model name)
# forecast df always has columns: date, actual, predicted
# =====================================================

run_models <- function(clean_data, model_type, horizon, mode) {

  # ── PROPHET ──────────────────────────────────────
  if (model_type == "Prophet") {

    prophet_df     <- prepare_prophet_df(clean_data)
    prophet_df$ds  <- as.Date(prophet_df$ds)   # guarantee Date type

    splitp    <- split_prophet(prophet_df, test_window = horizon)
    model     <- train_prophet(splitp$train_df)

    # evaluate_prophet now uses make_future_dataframe internally
    result    <- evaluate_prophet(model, splitp$test_df)

    forecast_df <- data.frame(
      date      = as.Date(result$forecast$ds),
      actual    = result$forecast$actual,
      predicted = result$forecast$predicted
    )

    return(list(
      forecast = forecast_df,
      accuracy = result$accuracy,
      model    = "Prophet"
    ))
  }

  # ── ARIMAX ───────────────────────────────────────
  if (model_type == "ARIMAX") {

    y           <- ts(clean_data$pollution, frequency = 365)
    decomp_data <- decompose_df(y, clean_data)
    lagged_data <- create_lag(decomp_data)

    splits   <- split_df(lagged_data, test_window = horizon)
    train_df <- splits$train_df
    test_df  <- splits$test_df

    train_ts <- ts(train_df$remainder, frequency = 365)
    exoregs  <- exogenous_regressors(train_df, test_df)

    fc_rem   <- fit_arima(train_ts, exoregs$xreg_train, exoregs$xreg_test, h = horizon)
    final_fc <- recons(fc_rem, train_df$trend, train_df$seasonal, h = horizon)

    forecast_df <- data.frame(
      date      = as.Date(test_df$date[1:horizon]),
      actual    = test_df$pollution[1:horizon],
      predicted = as.numeric(final_fc)
    )

    accuracy <- data.frame(
      RMSE = sqrt(mean((forecast_df$actual - forecast_df$predicted)^2)),
      MAE  = mean(abs(forecast_df$actual  - forecast_df$predicted))
    )

    return(list(
      forecast = forecast_df,
      accuracy = accuracy,
      model    = "ARIMAX"
    ))
  }
}