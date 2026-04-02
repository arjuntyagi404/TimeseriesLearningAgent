recons <- function(fc_rem, trend, seasonal, h) {

  trend_ts <- ts(trend, frequency = 365)
  trend_fc <- forecast(auto.arima(trend_ts), h = h)$mean

  seasonal_fc <- rep(
    tail(seasonal, 365),
    length.out = h
  )

  stopifnot(
    length(trend_fc) == h,
    length(seasonal_fc) == h,
    length(fc_rem$mean) == h
  )

  final_fc <- as.numeric(fc_rem$mean) +
              as.numeric(trend_fc) +
              as.numeric(seasonal_fc)

  return(final_fc)
}
