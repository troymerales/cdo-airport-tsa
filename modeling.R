library(ggplot2)
library(dplyr)
library(tidyr)

passenger <- read.csv("airline passenger data.csv")

x <- ts(passenger, start = c(2001, 1), frequency = 12)

diff_x <- diff(log_x, lag=12)
diff2_x<-diff(diff_x, lag=12)
diffr_x<-diff(diff2_x)

train <- window(diffr_x, end = c(2009, 12))

acf(train, xlim=c(0,2), main = "ACF of Log-transformed and Differenced Data") # spike up to lag 1
pacf(train,xlim=c(0,2), main = "PACF of Log-transformed and Differenced Data") # spike up to lag 1

# AR(1) or ARIMA(1,1,0)
ar1 <- arima(train, order = c(1, 0, 0))

# MA(1) or ARIMA(0,1,1)
ma1 <- arima(train, order = c(0, 0, 1))

# ARMA(1,1,1)
arma11 <- arima(train, order = c(1, 0, 1))

coeftest(ar1)
coeftest(ma1)
coeftest(arma11)

# p value sa tanan < 0.05 => all candidate models

AIC(ar1,ma1,arma11)
BIC(ar1,ma1,arma11)

# winner in terms of AIC/BIC
# lowest AIC = ARIMA(1,1,1), MA(1), AR(1)
# lowest BIC = ARIMA(1,1,1), MA(1), AR(1)

checkresiduals(arma11)
checkresiduals(ma1)
checkresiduals(ar1)
# residuals are not white noise for all models
# use GARCH family models

# adding seasonality ----------------------------------

#ARIMA(1,1,1)(1,1,1)[12]
sarma11 <- arima(train, order = c(1, 0, 1), seasonal = list(order = c(1, 0, 1), period = 12))

#ARIMA(1,1,0)(1,1,0)[12]
sar1 <- arima(train, order = c(1, 0, 0), seasonal = list(order = c(1, 0, 0), period = 12))

#ARIMA(0,1,1)(0,1,1)[12]
sma1 <- arima(train, order = c(0, 0, 1), seasonal = list(order = c(0, 0, 1), period = 12))

coeftest(sar1)
coeftest(sma1)
coeftest(sarma11)

# p value sa tanan < 0.05 => all candidate models

AIC(sar1,sma1,sarma11)
BIC(sar1,sma1,sarma11)

# winner in terms of AIC/BIC
# lowest AIC = sarma1, sar1, sma1
# lowest BIC = sarma1, sar1, sma1

checkresiduals(sarma11) # has white noise residuals (no lag spikes), p = 0.9014 > 0.05
checkresiduals(sar1) # p = 0.9014 > 0.05 ==> white noise residuals, but has lag spikes
checkresiduals(sma1) # p = 0.9014 > 0.05 ==> white noise residuals, but has lag spikes

# choose model based on AIC/BIC ==> sarma11 or ARIMA(1,1,1)(1,1,1)[12]

# forecasting (w/o back transform) ----------------------------

my_forecast <- forecast(sarma11, h = 12)

# back transform ----------------------------------------------

pred_mean <- as.numeric(my_forecast$mean) 
pred_lower <- as.numeric(my_forecast$lower[,2]) 
pred_upper <- as.numeric(my_forecast$upper[,2])  

log_vals <- as.numeric(log_x)

n <- length(log_vals)
h <- length(pred_mean)

# containers
mean_log  <- c(log_vals, rep(NA, h))
lower_log <- c(log_vals, rep(NA, h))
upper_log <- c(log_vals, rep(NA, h))

# undo differencing
for(i in 1:h){
  
  t <- n + i
  
  # mean forecasts
  mean_log[t] <-
    pred_mean[i] +
    mean_log[t-1] +
    2 * mean_log[t-12] -
    2 * mean_log[t-13] -
    mean_log[t-24] +
    mean_log[t-25]
  
  # lower forecasts
  lower_log[t] <-
    pred_lower[i] +
    lower_log[t-1] +
    2 * lower_log[t-12] -
    2 * lower_log[t-13] -
    lower_log[t-24] +
    lower_log[t-25]
  
  # upper forecasts
  upper_log[t] <-
    pred_upper[i] +
    upper_log[t-1] +
    2 * upper_log[t-12] -
    2 * upper_log[t-13] -
    upper_log[t-24] +
    upper_log[t-25]
}

# keep only forecast part
mean_log  <- mean_log[(n+1):(n+h)]
lower_log <- lower_log[(n+1):(n+h)]
upper_log <- upper_log[(n+1):(n+h)]

# undo log
mean_forecast  <- exp(mean_log)
lower_forecast <- exp(lower_log)
upper_forecast <- exp(upper_log)

# convert to ts
forecast_ts <- ts(mean_forecast, start = c(2010, 1), frequency = frequency(x))
lower_ts <- ts(lower_forecast, start = c(2010, 1), frequency = frequency(x))
upper_ts <- ts(upper_forecast, start = c(2010, 1), frequency = frequency(x))

# plot ------------------------------------

# forecast dataframe
forecast_df <- data.frame(
  Time = time(forecast_ts),
  Forecast = as.numeric(forecast_ts),
  Lower = as.numeric(lower_ts),
  Upper = as.numeric(upper_ts)
)

ggplot() +
  geom_ribbon(data = forecast_df,
              aes(x = Time,
                  ymin = Lower,
                  ymax = Upper,
                  fill = "95% Prediction Interval"),
              alpha = 0.3) +
  geom_line(data = df,
            aes(x = time,
                y = value,
                color = "Original"),
            linewidth = 1) +
  geom_line(data = forecast_df,
            aes(x = Time,
                y = Forecast,
                color = "Forecast"),
            linewidth = 1,
            linetype = "solid") +
  labs(title = "Forecast with 95% Prediction Intervals",
       x = "Time",
       y = "Values",
       color = "",
       fill = "") +
  theme_minimal()

actual_x <- window(x, start = c(2010, 1), end = c(2010, 12))
forecast_x <- window(forecast_ts, start = c(2010, 1), end = c(2011, 1))

actual <- as.numeric(actual_x)
pred   <- as.numeric(forecast_x)

rmse <- sqrt(mean((actual - pred)^2))
mape <- mean(abs((actual - pred) / actual)) * 100

rmse # 17331.45
mape # 15.6286