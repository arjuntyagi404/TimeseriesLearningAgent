decompose_df <-function(y,df){

    

    stl_fit<-stl(y,s.window="periodic")

    #aqi = trend + season + remainder
    trend<-as.numeric(stl_fit$time.series[, "trend"])
    seasonal<- as.numeric(stl_fit$time.series[, "seasonal"])
    remainder<- as.numeric(stl_fit$time.series[, "remainder"])

    df_decomp <- df |>
    mutate(
    trend = trend,
    seasonal = seasonal,
    remainder = remainder
    )   

    return(df_decomp)
    
}


