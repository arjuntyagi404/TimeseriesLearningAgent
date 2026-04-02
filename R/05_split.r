split_df<-function(df_lagged,test_window){




train_df <- df_lagged[1:(nrow(df_lagged) - test_window), ]
test_df  <- df_lagged[(nrow(df_lagged) - test_window + 1):nrow(df_lagged), ]


train_ts <- ts(
  train_df$remainder,
  frequency = 365
)

message("Train/test split completed")
message("Train rows: ", nrow(train_df))
message("Validation/Test rows: ", nrow(test_df))

  
 return(list(
    train_df = train_df,
    test_df = test_df,
    train_ts = train_ts
  ))

}
