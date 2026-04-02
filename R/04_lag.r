create_lag<-function(df_decomp){

    df_lagged <- df_decomp |>
mutate(
rem_lag1 = lag(remainder, 1),
rem_lag7 = lag(remainder, 7),
rem_lag14 = lag(remainder, 14),
rem_lag30 = lag(remainder, 30),
rem_lag60 = lag(remainder, 60),
rem_lag365 = lag(remainder, 365),


wind_lag1 = lag(wnd_spd, 1),
temp_lag1 = lag(temp, 1),
dew_lag1 = lag(dew, 1)
) |>
drop_na()

return(df_lagged)
}