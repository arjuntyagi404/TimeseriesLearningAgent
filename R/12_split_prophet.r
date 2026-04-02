split_prophet <- function(df, test_window = 14) {

  n <- nrow(df)

  train_df <- df[1:(n - test_window), ]
  test_df  <- df[(n - test_window + 1):n, ]

  return(list(
    train_df = train_df,
    test_df  = test_df
  ))
}
