fit_arima <- function(train_ts,xreg_train,xreg_test,h){


library(lubridate)
library(forecast)


fit_arimax <- auto.arima(
  train_ts,
  xreg = xreg_train,
  seasonal = FALSE
)

fc_rem <- forecast(
  fit_arimax,
  xreg = xreg_test,
  h = h
)

message("ARIMAX model trained")
return(fc_rem)

}
