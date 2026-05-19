#Raye Oji 
#GWID: G38683484 
#Midterm

pacman::p_load(fredr, tidyverse, tsibble, urca, forecast, 
               tsbox, patchwork, tseries)

fredr_set_key("a02e03e6783feeaa7559e52ecb60fd58") 

# series 1 is the producer price index 

prod_price <- fredr(
  series_id = "WPU0381",
  observation_start = as.Date("1993-01-01"),  
  observation_end   = as.Date("2019-01-01")) %>%
  select(date,series_id,value) %>%
  mutate(index_first_diff =value-lag(value),
         index_second_diff =difference(value,differences= 2)) %>%
  tsibble(index=date) 

# Investigating the stationarity of the above time series with the four pieces of evidence

# Visual Inspection 

plot(prod_price$date, prod_price$value, type = 'l', 
     main = "Producer Price Index (PPI) for Apparel", 
     xlab = "Date (collected Monthly)",
     ylab = "% (Index 1982=100)")

# Autocorrelation Function 

acf(prod_price$value, 
    main = "Autocorrelation Function (ACF) for PPI")

# Augmented Dickey-Fuller Test
ur.df(prod_price$value, type = 'trend') 

# The Rule of Thumb: calculating delta y sd/y sd 

sd(prod_price$index_first_diff, na.rm = T)/sd(prod_price$value)

# series 1 is non-stationary so we REPEAT THE STEPS FOR THE FIRST DIFFERENCE

prod_price <- prod_price %>%
  mutate(prod_first_diff = difference(value, differences = 1))

# Visual Inspection 

plot(prod_price$date, prod_price$prod_first_diff, type = 'l',
     main = "First Difference of PPI",
     xlab = "Date (collected Monthly)",
     ylab = "% (Index 1982=100)")

par(mfrow = c(1,2))
plot(prod_price$date, prod_price$value, type = 'l', 
     main = "Producer Price Index (PPI) for Apparel", 
     xlab = "Date (collected Monthly)",
     ylab = "% (Index 1982=100)") ; plot(prod_price$date, prod_price$prod_first_diff, type = 'l',
       main = "First Difference of PPI",
       xlab = "Date (collected Monthly)",
       ylab = "% (Index 1982=100)")

# Autocorrelation Function 

acf(prod_price$prod_first_diff, 
    main = "ACF of PPI First Difference", 
    na.action = na.pass) 

par(mfrow = c(1,2))
acf(prod_price$value, 
    main = "Autocorrelation Function (ACF) for PPI") ; acf(prod_price$prod_first_diff, 
                              main = "ACF of PPI First Difference", 
                              na.action = na.pass) 

# Augmented Dickey-Fuller Test
ur.df(na.omit(prod_price$prod_first_diff), type = "none")

# The Rule of Thumb: calculating delta y sd/y sd 

sd(prod_price$index_second_diff, na.rm = TRUE) / 
  sd(prod_price$prod_first_diff, na.rm = TRUE)

#MOVING ON TO SERIES 2 

# series 2 is the consumer price index 

cons_price <- fredr(
  series_id = "CPIAPPSL",
  observation_start = as.Date("1993-01-01"),  
  observation_end   = as.Date("2019-01-01")) %>%
  select(date,series_id,value) %>%
  mutate(cons_first_diff =value-lag(value),
         cons_second_diff =difference(value,differences= 2)) %>%
  tsibble(index=date) 

# Investigating the stationarity of the above time series with the four pieces of evidence

# Visual Inspection 

plot(cons_price$date, cons_price$value, type = 'l', 
     main = "Consumer Price Index (CPI) for Apparel", 
     xlab = "Date (collected Monthly)",
     ylab = "% (Index 1982-1984=100)")

# Autocorrelation Function 

acf(cons_price$value, 
    main = "Autocorrelation Function (ACF) for CPI")

# Augmented Dickey-Fuller Test
ur.df(na.omit(cons_price$value), type = "drift")

# The Rule of Thumb: calculating delta y sd/y sd 

sd(cons_price$cons_first_diff, na.rm = T)/sd(cons_price$value)

# series 2 is non-stationary so we REPEAT THE STEPS FOR THE FIRST DIFFERENCE

cons_price <- cons_price %>%
  mutate(cons_first_diff = difference(value, differences = 1))

# Visual Inspection 

plot(cons_price$date, cons_price$cons_first_diff, type = 'l',
     main = "First Difference of CPI",
     xlab = "Date (collected Monthly)",
     ylab = "% (Index 1982-1984=100)")

# Autocorrelation Function 

acf(cons_price$cons_first_diff, 
    main = "ACF of CPI First Difference", 
    na.action = na.pass)

# Augmented Dickey-Fuller Test
ur.df(na.omit(cons_price$cons_first_diff), type = "none")

# The Rule of Thumb: calculating delta y sd/y sd 

sd(cons_price$cons_second_diff, na.rm = TRUE) / 
  sd(cons_price$cons_first_diff, na.rm = TRUE)

#MOVING ON TO SERIES 3 

# series 3 measures the employees in apparel manufacturing 

employees <- fredr(
  series_id = "CES3231500001",
  observation_start = as.Date("1993-01-01"),  
  observation_end   = as.Date("2019-01-01")) %>%
  select(date,series_id,value) %>%
  mutate(empl_first_diff =value-lag(value),
         empl_second_diff =difference(value,differences= 2), 
         empl_third_diff =difference(value,differences= 3)) %>%
  tsibble(index=date) 

# Investigating the stationarity of the above time series with the four pieces of evidence

# Visual Inspection 

plot(employees$date, employees$value, type = 'l', 
     main = "All Employees, Apparel Manufacturing ", 
     xlab = "Date (collected Monthly)",
     ylab = "Thousands of Persons")

# Autocorrelation Function 

acf(employees$value, 
    main = "ACF for Apparel Employees") 

# Augmented Dickey-Fuller Test
ur.df(na.omit(employees$value), type = "trend")

# The Rule of Thumb: calculating delta y sd/y sd 

sd(employees$empl_first_diff, na.rm = T)/sd(employees$value)

# series 3 is non-stationary so we REPEAT THE STEPS FOR THE FIRST DIFFERENCE

employees <- employees %>%
  mutate(empl_first_diff = difference(value, differences = 1))

# Visual Inspection 

plot(employees$date, employees$empl_first_diff, type = 'l',
     main = "First Difference of Apparel Employees",
     xlab = "Date (collected Monthly)",
     ylab = "Thousands of Persons")

# Autocorrelation Function 

acf(employees$empl_first_diff, 
    main = "ACF of Employees First Difference", 
    na.action = na.pass)

# Augmented Dickey-Fuller Test
ur.df(na.omit(employees$empl_first_diff), type = "none")

# The Rule of Thumb: calculating delta y sd/y sd 

sd(employees$empl_second_diff, na.rm = TRUE) / 
  sd(employees$empl_first_diff, na.rm = TRUE)

#MOVING ON TO SERIES 4 

# series 4 measures the inventory to sales ratio for retail clothing stores 

retail_ratio <- fredr(
  series_id = "MRTSIR448USS",
  observation_start = as.Date("1993-01-01"),  
  observation_end   = as.Date("2019-01-01")) %>%
  select(date,series_id,value) %>%
  mutate(ratio_first_diff =value-lag(value),
         ratio_second_diff =difference(value,differences= 2), 
         ratio_third_diff =difference(value,differences= 3)) %>%
  tsibble(index=date) 

# Investigating the stationarity of the above time series with the four pieces of evidence

# Visual Inspection 

plot(retail_ratio$date, retail_ratio$value, type = 'l', 
     main = "Retail Inventory/Sales Ratio", 
     xlab = "Date (collected Monthly)",
     ylab = "Ratio")

# Autocorrelation Function 

acf(retail_ratio$value, 
    main = "ACF for Inventory/Sales Ratio") 

# Augmented Dickey-Fuller Test
ur.df(na.omit(retail_ratio$value), type = "drift")

# The Rule of Thumb: calculating delta y sd/y sd 

sd(retail_ratio$ratio_first_diff, na.rm = T)/sd(retail_ratio$value) 

# series 4 is non-stationary so we REPEAT THE STEPS FOR THE FIRST DIFFERENCE

retail_ratio <- retail_ratio %>%
  mutate(ratio_first_diff = difference(value, differences = 1))

# Visual Inspection 

plot(retail_ratio$date, retail_ratio$ratio_first_diff, type = 'l',
     main = "First Difference of Retail Inventory/Sales Ratio",
     xlab = "Date (collected Monthly)",
     ylab = "Ratio")

# Autocorrelation Function 

acf(retail_ratio$ratio_first_diff, 
    main = "ACF of Inventory/Sales Ratio First Difference", 
    na.action = na.pass)

# Augmented Dickey-Fuller Test
ur.df(na.omit(retail_ratio$ratio_first_diff), type = "none")

# The Rule of Thumb: calculating delta y sd/y sd 

sd(retail_ratio$ratio_second_diff, na.rm = TRUE) / 
  sd(retail_ratio$ratio_first_diff, na.rm = TRUE)

# MODELING SERIES 1 (PPI) FOR THE REST OF THE ANALYSIS 

# Convert to time series (monthly frequency)
ppi_ts <- ts(prod_price$value, start = c(1993, 1), frequency = 12)

# Take the log of the PPI series so results are rate of change in % which aligns 
# better with my research question. 

log_ppi <- log(ppi_ts)

# Split into train (1:(T-6)) and test ((T-5):T) 

library(forecast)

h <- 6
T <- length(log_ppi)
train <- head(log_ppi, T - h)
test <- tail(log_ppi, h) 

#making sure it was split correctly 
length(train) + length(test) == length(log_ppi) #checking for TRUE

#taking first difference given we determined PPI was of order I(1) 

train_diff <- diff(train) #the stationary data

# Evaluate the ACF and PACF of the stationary data to determine what model to
# start analysis with

par(mfrow = c(1,2))
acf(train_diff, 
    main = "ACF for Log of PPI First Difference") ; pacf(train_diff, 
                                  main = "PACF for Log of PPI First Difference", 
                                  na.action = na.pass) 

#comparing ARIMA models 

model_1 <- Arima(y = train, order = c(2, 1, 0), 
                 seasonal = c(0, 0, 0), 
                 include.mean = T)

model_2 <- Arima(y = train, order = c(1, 1, 0), 
                 seasonal = c(0, 0, 0), 
                 include.mean = T) 

model_3 <- Arima(y = train, order = c(0, 1, 1), #maintaining general to specific
                 seasonal = c(0, 0, 0), 
                 include.mean = T) 

#model 2 performed best so far so we keep p = 1 

model_4 <- Arima(y = train, order = c(1, 1, 1), 
                 seasonal = c(0, 0, 0), 
                 include.mean = T) 

model_1 
model_2 
model_3 
model_4 

model_5 <- Arima(y = train, order = c(1, 1, 2), #trying another q value to make sure
                 seasonal = c(0, 0, 0), 
                 include.mean = T) 
model_5 

#model 4 performed best overall 

checkresiduals(model_1) 
checkresiduals(model_2) 
checkresiduals(model_3) 
checkresiduals(model_4) 
checkresiduals(model_5) 

#forecasting with my models 

# Forecast next 6 months for my three most representative models
fcast_m2 <- forecast(model_2, h = 6)  # ARIMA(1,1,0)
fcast_m3 <- forecast(model_3, h = 6)  # ARIMA(0,1,1)
fcast_m4 <- forecast(model_4, h = 6)  # ARIMA(1,1,1) 

autoplot(fcast_m2) + ggtitle("ARIMA(1,1,0) Forecast")
autoplot(fcast_m3) + ggtitle("ARIMA(0,1,1) Forecast")
autoplot(fcast_m4) + ggtitle("ARIMA(1,1,1) Forecast")

forecast_matrix <- data.frame(Date = time(tail(test, h)),
                              ARIMA_110 = fcast_m2$mean,
                              ARIMA_011 = fcast_m3$mean,
                              ARIMA_111 = fcast_m4$mean,
                              Actual = test)

matplot(forecast_matrix$Date, 
        forecast_matrix[,2:5], 
        type = "l", lty = 1, 
        col = c("blue", "green", "red", "black"),
        main = "Forecast Comparison: Log(PPI)",
        ylab = "Log(Index, 1982=100)",
        xlab = "Date")
legend("topleft", 
       legend = c("ARIMA(1,1,0)", "ARIMA(0,1,1)", "ARIMA(1,1,1)", "Actual"),
       col = c("blue", "green", "red", "black"), lty = 1)

rmse <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2))
}

rmse_values <- data.frame(
  Model = c("ARIMA(1,1,0)", "ARIMA(0,1,1)", "ARIMA(1,1,1)"),
  RMSE = c(
    rmse(forecast_matrix$Actual, forecast_matrix$ARIMA_110),
    rmse(forecast_matrix$Actual, forecast_matrix$ARIMA_011),
    rmse(forecast_matrix$Actual, forecast_matrix$ARIMA_111)
  )
)


print(rmse_values)


best_model <- rmse_values[which.min(rmse_values$RMSE), ]
best_model

#FORECAST COMBOS

# Individual forecasts from two non-best models
fcast_ar  <- forecast(model_2, h = h)  # ARIMA(1,1,0)
fcast_ma  <- forecast(model_3, h = h)  # ARIMA(0,1,1)
fcast_best <- forecast(model_4, h = h) # ARIMA(1,1,1) - best model

# Granger–Ramanathan regression 
forecast_matrix <- data.frame(
  Actual = as.numeric(test),
  ARIMA_110 = as.numeric(fcast_ar$mean),
  ARIMA_011 = as.numeric(fcast_ma$mean)
)


grngr_ram <- lm(Actual ~ ARIMA_110 + ARIMA_011, data = forecast_matrix)


forecast_matrix <- forecast_matrix %>%
  mutate(Combined_GR = fitted.values(grngr_ram),
         Best_ARIMA_111 = as.numeric(fcast_best$mean))


print(forecast_matrix)

# Evaluate forecast performance (RMSE)
rmse <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2))
}

rmse_gr <- rmse(forecast_matrix$Actual, forecast_matrix$Combined_GR)
rmse_best <- rmse(forecast_matrix$Actual, forecast_matrix$Best_ARIMA_111)

rmse_gr
rmse_best


