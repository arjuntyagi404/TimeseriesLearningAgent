
clean_data<- function(df){



df$date <- as.Date(df$date)

library(dplyr)
library(tidyverse)
df <- arrange(df, date)

if (nrow(df) < 10) {
    stop("Dataset too small for training")
}

return(df)

}
