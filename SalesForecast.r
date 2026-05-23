
#install.packages(c("fable", "fabletools"))
library(dplyr)
library(fable)
library(fabletools)



# Load the data
setwd("C:/Users/carba/Documents/Projects/Research/BRMO")
sales_files <- list.files(pattern = "sales_data_.*\\.csv$")
sales_data <- lapply(sales_files, read.csv)

colnames(sales_data[[1]]) <- c("date", "sales")

sales_ts <- sales_data[[1]] %>%
  mutate(date = as.Date(date))
  
cv_data <- sales_ts |>
  stretch_tsibble(.init = 365, .step = 30)

cv_fit <- cv_data %>%
  model(
    arima_fourier = ARIMA(log_vol ~ fourier(K=5))
  )

cv_fc <- cv_fit %>%
  forecast(h = "30 days")

results <- cv_fc %>%
  accuracy(sales_ts) %>%
  as_tsibble(index = date)





