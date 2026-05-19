#Raye Oji 
#GWID: G38683484 
#Final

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


# Combine all series into one aligned data frame
cointegrate_df <- prod_price %>%
  as_tibble() %>%
  select(PPI = value) %>%
  bind_cols(
    cons_price %>% as_tibble() %>% select(CPI = value),
    employees %>% as_tibble() %>% select(EMP = value),
    retail_ratio %>% as_tibble() %>% select(INV = value)
  ) %>%
  drop_na()

# Convert to time series object (monthly)
start_year  <- as.numeric(format(min(cointegrate_df$date), "%Y"))
start_month <- as.numeric(format(min(cointegrate_df$date), "%m"))

cointegrate_ts <- ts(
  cointegrate_df,
  start = c(start_year, start_month),
  frequency = 12
)

#ENGLER GRANGER :are any cointegrated?

#cpi/ppi
eg_ppi_cpi <- lm(PPI ~ CPI, data = cointegrate_df)
resid_ppi_cpi <- residuals(eg_ppi_cpi)

summary(ur.df(resid_ppi_cpi, type = "none"))

#cpi/employment
eg_cpi_emp <- lm(CPI ~ EMP, data = cointegrate_df)
resid_cpi_emp <- residuals(eg_cpi_emp)

summary(ur.df(resid_cpi_emp, type = "none"))

#cpi/inventory:sales ratio 
eg_cpi_inv <- lm(CPI ~ INV, data = cointegrate_df)
resid_cpi_inv <- residuals(eg_cpi_inv)

summary(ur.df(resid_cpi_inv, type = "none")) 

#ppi/inventory:sales ratio 
eg_ppi_inv <- lm(PPI ~ INV, data = cointegrate_df)
resid_ppi_inv <- residuals(eg_ppi_inv)

summary(ur.df(resid_ppi_inv, type = "none")) 

#ppi/employment
eg_ppi_emp <- lm(PPI ~ EMP, data = cointegrate_df)
resid_ppi_emp <- residuals(eg_ppi_emp)

summary(ur.df(resid_ppi_emp, type = "none"))

#JOHANSEN TEST: how many are cointegrated?

library(urca)

johansen_test <- ca.jo(
  cointegrate_ts,
  type  = "trace",
  ecdet = "const",
  K     = 2
)
summary(johansen_test) 

library(vars)
#vecm model because johansen says there is cointegration 

vecm_fit <- cajorls(
  johansen_test,
  r = 3 #based on johansen results
)

summary(vecm_fit$rlm)

vecm_var <- vec2var(
  johansen_test,
  r = 3
) 

serial.test(
  vecm_var,
  lags.pt = 12,
  type = "PT.asymptotic"
)


# INNOVATION ACCOUNTING FOR THE VECM 

# compute generalized IRFs
irf_cpi <- irf(
  vecm_var,
  impulse  = "CPI",
  response = c("PPI", "CPI", "EMP", "INV"),
  n.ahead  = 24,
  boot     = TRUE,
  runs     = 500,
  ortho    = FALSE
)

plot(irf_cpi) 

irf_ppi <- irf(
  vecm_var,
  impulse  = "PPI",
  response = c("PPI", "CPI", "EMP", "INV"),
  n.ahead  = 24,
  boot     = TRUE,
  runs     = 500,
  ortho    = FALSE
)

plot(irf_ppi) 

irf_emp <- irf(
  vecm_var,
  impulse  = "EMP",
  response = c("PPI", "CPI", "EMP", "INV"),
  n.ahead  = 24,
  boot     = TRUE,
  runs     = 500,
  ortho    = FALSE
)

plot(irf_emp) 

irf_inv <- irf(
  vecm_var,
  impulse  = "INV",
  response = c("PPI", "CPI", "EMP", "INV"),
  n.ahead  = 24,
  boot     = TRUE,
  runs     = 500,
  ortho    = FALSE
)

plot(irf_inv) 

# 2. Forecast Error Variance Decompositions 

fevd_results <- fevd(vecm_var, n.ahead = 24)

# Print FEVD tables for each variable
fevd_results$PPI
fevd_results$CPI
fevd_results$EMP
fevd_results$INV

#plot FEVDs
plot(fevd_results)

# Plot only the 4 variables you want (PPI, CPI, EMP, INV)

plot(fevd_results, names = c("PPI", "CPI", "EMP", "INV"))


## FORECAST COMPARISON: ARIMA vs. VECM   

# using PPI 
ppi_ts <- cointegrate_ts[, "PPI"]

# Define forecast horizon 
h <- 6
n <- length(ppi_ts)

# Create training and test sets
ppi_train <- window(ppi_ts, end = c(time(ppi_ts)[n - h]))
ppi_test  <- window(ppi_ts, start = c(time(ppi_ts)[n - h + 1]))

## 1. UNIVARIATE ARIMA(1,1,1) FORECASTS  
library(forecast)

arima_fit <- Arima(ppi_train, order = c(1,1,1))
arima_fc <- forecast(arima_fit, h = h)

## 2. VECM → VAR REPRESENTATION FORECASTS 
library(vars)

vecm_fc <- predict(vecm_var, n.ahead = h)

# Extract PPI forecasts from VECM output
ppi_fc_vecm <- vecm_fc$fcst$PPI[, "fcst"]

## 3. COMPUTE RMSE FOR BOTH MODELS        
# Convert test set to numeric
actual <- as.numeric(ppi_test)

# ARIMA RMSE
rmse_arima <- sqrt(mean((arima_fc$mean - actual)^2))

# VECM RMSE
rmse_vecm  <- sqrt(mean((ppi_fc_vecm - actual)^2))

rmse_arima
rmse_vecm 

## 4. PLOT THE COMPARISON

library(forecast)
library(ggplot2)

# 1. Define the zoom window
# We start the plot 12 periods before the forecast starts to see the recent trend
zoom_start <- start(ppi_test)[1] - 2  # Adjusts the year or period back slightly

# 2. Create the plot with xlim
autoplot(ppi_train) +
  autolayer(arima_fc, series = "ARIMA", PI = FALSE) + 
  autolayer(ppi_test, series = "Actual") +
  autolayer(ts(ppi_fc_vecm, start = start(ppi_test), frequency = frequency(ppi_test)), 
            series = "VECM") +
  # This line zooms the x-axis
  coord_cartesian(xlim = c(zoom_start, max(time(ppi_test)))) +
  ggtitle("PPI Forecast Comparison: Focused View (Last 6 Periods)") +
  xlab("Time") + ylab("PPI") +
  theme_minimal() +
  guides(colour = guide_legend(title = "Models")) 

#exporting my data for submission 

write.csv(cointegrate_df, "raye_final_data.csv", row.names = FALSE)
getwd()

