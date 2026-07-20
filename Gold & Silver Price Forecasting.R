library(readxl)
library(forecast)
library(tseries)
library(ggplot2)

# ======================
# LOAD DATA
# ======================
data <- read_excel("C:/Users/ACER/OneDrive/Documents/Gold & Silver Price Data.xlsx")

colnames(data) <- c("Date", "Gold", "Silver")
str(data)
head(data)
tail(data)

data$Date <- as.Date(data$Date)

# ======================
# TIME SERIES
# ======================
ts_Gold   <- ts(data$Gold,   
             start=c(2021,1), 
             frequency=12)
ts_Silver <- ts(data$Silver, 
             start=c(2021,1), 
             frequency=12)

ts_Silver <- ts(data$Silver_log, 
             start=c(2021,1), 
             frequency=12)

# First Plot
plot(ts_Gold,
     main = "Time Series Gold Price",
     xlab = "Year",
     ylab = "Price")

plot(ts_Silver,
     main = "Time Series Silver Price",
     xlab = "Year",
     ylab = "Price")

# ======================
# SPLIT DATA (BENAR)
# ======================
# Gold
train_G <- ts_Gold[1:50]
test_G  <- ts_Gold[51:60]

train_G_ts <- ts(train_G, start = c(2021,1), frequency = 12)
test_G_ts  <- ts(test_G, start = c(2025,3), frequency = 12)

length(train_G)
length(test_G)

# Silver
train_S <- ts_Silver[1:50]
test_S  <- ts_Silver[51:60]

train_S_ts <- ts(train_S, start = c(2021,1), frequency = 12)
test_S_ts  <- ts(test_S, start = c(2025,3), frequency = 12)

length(train_S)
length(test_S)

# ======================
# STATIONARY TEST
# ======================
adf.test(train_G_ts)
adf.test(train_S_ts)

# ======================
# DIFFERENCING
# ======================
# Gold
diff_G <- diff(train_G_ts)
adf.test(diff_G)
plot(diff_G,
     main = "Gold After Differencing",
     ylab = "Differenced Value",
     xlab = "Time")
# Silver
diff_S <- diff(train_S_ts)
adf.test(diff_S)
plot(diff_S,
     main = "Silver After Differencing",
     ylab = "Differenced Value",
     xlab = "Time")

# ======================
# ACF & PACF
# ======================
# Gold
acf(as.numeric(diff_G), lag.max = 20, main = "ACF Gold")
pacf(as.numeric(diff_G), lag.max = 20, main = "PACF Gold")
# Silver
acf(as.numeric(diff_S), lag.max = 20, main = "ACF Silver")
pacf(as.numeric(diff_S), lag.max = 20, main = "PACF Silver")

# ======================
# MODEL CANDIDATE
# ======================
# GOLD
model_G1 <- Arima(train_G_ts, order = c(0,1,1))
model_G2 <- Arima(train_G_ts, order = c(0,1,2))
model_G3 <- Arima(train_G_ts, order = c(1,1,1))
model_G4 <- Arima(train_G_ts, order = c(4,1,1))
model_G5 <- Arima(train_G_ts, order = c(0,2,1))
model_G6 <- Arima(train_G_ts, order = c(0,2,2))
model_G7 <- Arima(train_G_ts, order = c(1,2,0))
model_G8 <- Arima(train_G_ts, order = c(1,2,1))
model_G9 <- Arima(train_G_ts, order = c(1,2,2))
model_G10 <- Arima(train_G_ts, order = c(2,2,0))
model_G11 <- Arima(train_G_ts, order = c(2,2,1))
model_G12 <- Arima(train_G_ts, order = c(2,2,2))
model_G13 <- Arima(train_G_ts, order = c(1,1,1), include.drift = TRUE)
model_G14 <- Arima(train_G_ts, order = c(2,1,2), include.drift = TRUE)


# SILVER
model_S1 <- Arima(train_S_ts, order = c(0,1,1), include.drift = TRUE)
model_S2 <- Arima(train_S_ts, order = c(1,1,0))
model_S3 <- Arima(train_S_ts, order = c(2,1,0))
model_S4 <- Arima(train_S_ts, order = c(0,1,2))
model_S5 <- Arima(train_S_ts, order = c(2,1,1), include.drift = TRUE)
model_S6 <- Arima(train_S_ts, order = c(1,1,2))
model_S7 <- Arima(train_S_ts, order = c(2,1,2))
model_S8 <- Arima(train_S_ts, order = c(4,1,2))
model_S9 <- Arima(train_S_ts, order = c(1,1,1), include.drift = TRUE)
model_S10 <- Arima(train_S_ts, order = c(2,1,2), include.drift = TRUE)

auto.arima(train_S_ts)
final_S <- auto.arima(train_S_ts)

fc_S <- forecast(final_S, h=10)

accuracy(fc_S, test_S_ts)
# ======================
# FORECASTING
# ======================
fc_G1 <- forecast(model_G1, h=10)
fc_G2 <- forecast(model_G2, h=10)
fc_G3 <- forecast(model_G3, h=10)
fc_G4 <- forecast(model_G4, h=10)
fc_G5 <- forecast(model_G5, h=10)
fc_G6 <- forecast(model_G6, h=10)
fc_G7 <- forecast(model_G7, h=10)
fc_G8 <- forecast(model_G8, h=10)
fc_G9 <- forecast(model_G9, h=10)
fc_G10 <- forecast(model_G10, h=10)
fc_G11 <- forecast(model_G11, h=10)
fc_G12 <- forecast(model_G12, h=10)
fc_G13 <- forecast(model_G13, h=10)
fc_G14 <- forecast(model_G14, h=10)

fc_S1 <- forecast(model_S1, h=10)
fc_S2 <- forecast(model_S2, h=10)
fc_S3 <- forecast(model_S3, h=10)
fc_S4 <- forecast(model_S4, h=10)
fc_S5 <- forecast(model_S5, h=10)
fc_S6 <- forecast(model_S6, h=10)
fc_S7 <- forecast(model_S7, h=10)
fc_S8 <- forecast(model_S8, h=10)
fc_S9 <- forecast(model_S9, h=10)
fc_S10 <- forecast(model_S10, h=10)

# ======================
# ACCURACY
# ======================
acc_G1 <- accuracy(fc_G1, test_G_ts)
acc_G2 <- accuracy(fc_G2, test_G_ts)
acc_G3 <- accuracy(fc_G3, test_G_ts)
acc_G4 <- accuracy(fc_G4, test_G_ts)
acc_G5 <- accuracy(fc_G5, test_G_ts)
acc_G6 <- accuracy(fc_G6, test_G_ts)
acc_G7 <- accuracy(fc_G7, test_G_ts)
acc_G8 <- accuracy(fc_G8, test_G_ts)
acc_G9 <- accuracy(fc_G9, test_G_ts)
acc_G10 <- accuracy(fc_G10, test_G_ts)
acc_G11 <- accuracy(fc_G11, test_G_ts)
acc_G12 <- accuracy(fc_G12, test_G_ts)
acc_G13 <- accuracy(fc_G13, test_G_ts)
acc_G14 <- accuracy(fc_G14, test_G_ts)

# ======================
# SILVER ACCURACY (LOG TRANSFORM)
# ======================
actual_S <- exp(as.numeric(test_S_ts))

# Forecast back to original scale
forecasted_S1  <- exp(as.numeric(fc_S1$mean))
forecasted_S2  <- exp(as.numeric(fc_S2$mean))
forecasted_S3  <- exp(as.numeric(fc_S3$mean))
forecasted_S4  <- exp(as.numeric(fc_S4$mean))
forecasted_S5  <- exp(as.numeric(fc_S5$mean))
forecasted_S6  <- exp(as.numeric(fc_S6$mean))
forecasted_S7  <- exp(as.numeric(fc_S7$mean))
forecasted_S8  <- exp(as.numeric(fc_S8$mean))
forecasted_S9  <- exp(as.numeric(fc_S9$mean))
forecasted_S10 <- exp(as.numeric(fc_S10$mean))
# MAPE
mape_S1  <- mean(abs((actual_S - forecasted_S1)/actual_S))*100
mape_S2  <- mean(abs((actual_S - forecasted_S2)/actual_S))*100
mape_S3  <- mean(abs((actual_S - forecasted_S3)/actual_S))*100
mape_S4  <- mean(abs((actual_S - forecasted_S4)/actual_S))*100
mape_S5  <- mean(abs((actual_S - forecasted_S5)/actual_S))*100
mape_S6  <- mean(abs((actual_S - forecasted_S6)/actual_S))*100
mape_S7  <- mean(abs((actual_S - forecasted_S7)/actual_S))*100
mape_S8  <- mean(abs((actual_S - forecasted_S8)/actual_S))*100
mape_S9  <- mean(abs((actual_S - forecasted_S9)/actual_S))*100
mape_S10 <- mean(abs((actual_S - forecasted_S10)/actual_S))*100
# RMSE
rmse_S1  <- sqrt(mean((actual_S - forecasted_S1)^2))
rmse_S2  <- sqrt(mean((actual_S - forecasted_S2)^2))
rmse_S3  <- sqrt(mean((actual_S - forecasted_S3)^2))
rmse_S4  <- sqrt(mean((actual_S - forecasted_S4)^2))
rmse_S5  <- sqrt(mean((actual_S - forecasted_S5)^2))
rmse_S6  <- sqrt(mean((actual_S - forecasted_S6)^2))
rmse_S7  <- sqrt(mean((actual_S - forecasted_S7)^2))
rmse_S8  <- sqrt(mean((actual_S - forecasted_S8)^2))
rmse_S9  <- sqrt(mean((actual_S - forecasted_S9)^2))
rmse_S10 <- sqrt(mean((actual_S - forecasted_S10)^2))

# ======================
# ERROR TABLE
# ======================
error_G <- data.frame(
  Model = paste0("G", 1:14),
  ARIMA = c("(0,1,1)", "(0,1,2)", "(1,1,1)", "(4,1,1)", "(0,2,1)","(0,2,2)", 
            "(1,2,0)", "(1,2,1)", "(1,2,2)", "(2,2,0)", "(2,2,1)", "(2,2,2)",
            "(1,1,1)+drift", "(2,1,2)+drift"),
  RMSE = c(acc_G1[2,"RMSE"], acc_G2[2,"RMSE"], acc_G3[2,"RMSE"], acc_G4[2,"RMSE"], 
           acc_G5[2,"RMSE"], acc_G6[2,"RMSE"], acc_G7[2,"RMSE"], acc_G8[2,"RMSE"], 
           acc_G9[2,"RMSE"], acc_G10[2,"RMSE"], acc_G11[2,"RMSE"], acc_G12[2,"RMSE"], 
           acc_G13[2,"RMSE"], acc_G14[2,"RMSE"]),
  MAPE = c(acc_G1[2,"MAPE"], acc_G2[2,"MAPE"], acc_G3[2,"MAPE"], acc_G4[2,"MAPE"], 
           acc_G5[2,"MAPE"], acc_G6[2,"MAPE"], acc_G7[2,"MAPE"], acc_G8[2,"MAPE"], 
           acc_G9[2,"MAPE"], acc_G10[2,"MAPE"], acc_G11[2,"MAPE"], acc_G12[2,"MAPE"], 
           acc_G13[2,"MAPE"], acc_G14[2,"MAPE"])
)

error_S <- data.frame(
  Model = paste0("S", 1:10),
  ARIMA = c("(0,1,1)+drift", "(1,1,0)", "(2,1,0)", "(0,1,2)",
            "(2,1,1)+drift", "(1,1,2)", "(2,1,2)", "(4,1,2)",
            "(1,1,1)+drift", "(2,1,2)+drift"),
  RMSE = c(rmse_S1, rmse_S2, rmse_S3,
           rmse_S4, rmse_S5, rmse_S6,
           rmse_S7, rmse_S8, rmse_S9,
           rmse_S10),
           
  MAPE = c(mape_S1, mape_S2, mape_S3,
           mape_S4, mape_S5, mape_S6,
           mape_S7, mape_S8, mape_S9,
           mape_S10)
)

error_G_sorted <- error_G[order(error_G$RMSE), ]
error_S_sorted <- error_S[order(error_S$RMSE), ]

error_G_sorted
error_S_sorted

# pilih terbaik
best_G <- error_G_sorted[1, ]
best_S <- error_S_sorted[1, ]

best_G
best_S

# ======================
# FINAL MODEL
# ======================
final_G <- Arima(train_G_ts, order = c(1,2,0))
final_S <- Arima(train_S_ts, order = c(0,1,1), include.drift = TRUE)

# ======================
# RESIDUAL CHECK
# ======================
checkresiduals(final_G)
checkresiduals(final_S)

# =========================
# FINAL FORECAST
# =========================
fc_G <- forecast(final_G, h = 10)
fc_S <- forecast(final_S, h = 10)

# =========================
# COMPARISON TABLE
# =========================
comparison_G <- data.frame(
  Time = time(test_G_ts),
  Actual = as.numeric(test_G_ts),
  Forecast = as.numeric(fc_G$mean),
  Lower = as.numeric(fc_G$lower[,1]),
  Upper = as.numeric(fc_G$upper[,1])
)

comparison_S <- data.frame(
  Time = time(test_S_ts),
  Actual = exp(as.numeric(test_S_ts)),
  Forecast = exp(as.numeric(fc_S$mean)),
  Lower = exp(as.numeric(fc_S$lower[,1])),
  Upper = exp(as.numeric(fc_S$upper[,1]))
)

# Label waktu

time_labels <- format(seq(as.Date("2025-03-01"), by = "month", length.out = 10), "%b %Y")

comparison_G$Time <- time_labels
comparison_S$Time <- time_labels

comparison_G
comparison_S

# =========================
# PLOT FORECASTING
# =========================
# GOLD
# =========================
plot(fc_G, main = "Forecast vs Actual - Gold", lwd = 2)

forecast_line_G <- ts(
  c(tail(train_G_ts, 1), as.numeric(fc_G$mean)),
  start = time(train_G_ts)[length(train_G_ts)],
  frequency = 12
)

lines(forecast_line_G, col = "blue", lwd = 2)

actual_line_G <- ts(
  c(tail(train_G_ts, 1), as.numeric(test_G_ts)),
  start = time(train_G_ts)[length(train_G_ts)],
  frequency = 12
)

lines(actual_line_G, col = "red", lwd = 2)

legend("topleft",
       legend = c("Forecast", "Actual Test"),
       col = c("blue", "red"),
       lty = 1,
       lwd = 2,
       bty = "n")

# Silver
plot(fc_S, main = "Forecast vs Actual - Silver", lwd = 2)

forecast_line_S <- ts(
  c(tail(train_S_ts, 1), as.numeric(fc_S$mean)),
  start = time(train_S_ts)[length(train_S_ts)],
  frequency = 12
)

lines(forecast_line_S, col = "blue", lwd = 2)

actual_line_S <- ts(
  c(tail(train_S_ts, 1), as.numeric(test_S_ts)),
  start = time(train_S_ts)[length(train_S_ts)],
  frequency = 12
)

lines(actual_line_S, col = "red", lwd = 2)

legend("topleft",
       legend = c("Forecast", "Actual Test"),
       col = c("blue", "red"),
       lty = 1,
       lwd = 2,
       bty = "n")


# ===========================================
# SARIMA MODEL FOR SILVER
# ===========================================
# Seasonality Check
ggseasonplot(ts_Silver) + theme_classic()


# Sarima Candidates
model_S1 <- Arima(train_S_ts,
                  order = c(0,1,1),
                  seasonal = list(order = c(0,1,1), period=12))
model_S2 <- Arima(train_S_ts,
                  order = c(1,1,1),
                  seasonal = list(order = c(0,1,1), period =12))
model_S3 <- Arima(train_S_ts,
                  order = c(1,1,0),
                  seasonal = list(order = c(1,1,0), period = 12))
model_S4 <- Arima(train_S_ts,
                  order = c(0,1,1),
                  seasonal = list(order = c(1,1,0), period = 12))
model_S5 <- Arima(train_S_ts,
                  order = c(1,1,1),
                  seasonal = list(order = c(1,1,1), period = 12))
model_S6 <- Arima(train_S_ts,
                  order = c(2,1,1),
                  seasonal = list(order = c(1,1,1), period = 12))
model_S7 <- Arima(train_S_ts,
                  order = c(0,1,1),
                  seasonal = list(order = c(1,1,1), period = 12))
model_S8 <- Arima(train_S_ts,
                  order = c(1,1,0),
                  seasonal = list(order = c(0,1,1), period = 12))
model_S9 <- Arima(train_S_ts,
                  order = c(0,1,2),
                  seasonal = list(order = c(0,1,1), period = 12))
model_S10 <- Arima(train_S_ts,
                   order = c(2,1,0),
                   seasonal = list(order = c(0,1,1), period = 12))
model_S11 <- Arima(train_S_ts,
                   order = c(1,1,2),
                   seasonal = list(order = c(0,1,1), period = 12))
model_S12 <- Arima(train_S_ts,
                   order = c(2,1,1),
                   seasonal = list(order = c(0,1,1), period = 12))
model_S13 <- Arima(train_S_ts,
                   order = c(0,1,1),
                   seasonal = list(order = c(1,1,0), period = 12))
model_S14 <- Arima(train_S_ts,
                   order = c(1,1,1),
                   seasonal = list(order = c(1,1,0), period = 12))

fc_S1 <- forecast(model_S1, h=10)
fc_S2 <- forecast(model_S2, h=10)
fc_S3 <- forecast(model_S3, h=10)
fc_S4 <- forecast(model_S4, h=10)
fc_S5 <- forecast(model_S5, h=10)
fc_S6 <- forecast(model_S6, h=10)
fc_S7 <- forecast(model_S7, h=10)
fc_S8 <- forecast(model_S8, h=10)
fc_S9 <- forecast(model_S9, h=10)
fc_S10 <- forecast(model_S10, h=10)
fc_S11 <- forecast(model_S11, h=10)
fc_S12 <- forecast(model_S12, h=10)
fc_S13 <- forecast(model_S13, h=10)
fc_S14 <- forecast(model_S14, h=10)

# ======================
# ACCURACY
# ======================
acc_S1 <- accuracy(fc_S1, test_S_ts)
acc_S2 <- accuracy(fc_S2, test_S_ts)
acc_S3 <- accuracy(fc_S3, test_S_ts)
acc_S4 <- accuracy(fc_S4, test_S_ts)
acc_S5 <- accuracy(fc_S5, test_S_ts)
acc_S6 <- accuracy(fc_S6, test_S_ts)
acc_S7 <- accuracy(fc_S7, test_S_ts)
acc_S8 <- accuracy(fc_S8, test_S_ts)
acc_S9 <- accuracy(fc_S9, test_S_ts)
acc_S10 <- accuracy(fc_S10, test_S_ts)
acc_S11 <- accuracy(fc_S11, test_S_ts)
acc_S12 <- accuracy(fc_S12, test_S_ts)
acc_S13 <- accuracy(fc_S13, test_S_ts)
acc_S14 <- accuracy(fc_S14, test_S_ts)


# ERROR TABLE
error_S <- data.frame(
  Model = paste0("S", 1:14),
  
  error_S <- data.frame(
    Model = paste0("S", 1:14),
    
    SARIMA = c(
      "(0,1,1)(0,1,1)[12]",
      "(1,1,1)(0,1,1)[12]",
      "(1,1,0)(1,1,0)[12]",
      "(0,1,1)(1,1,0)[12]",
      "(1,1,1)(1,1,1)[12]",
      "(2,1,1)(1,1,1)[12]",
      "(0,1,1)(1,1,1)[12]",
      "(1,1,0)(0,1,1)[12]",
      "(0,1,2)(0,1,1)[12]",
      "(2,1,0)(0,1,1)[12]",
      "(1,1,2)(0,1,1)[12]",
      "(2,1,1)(0,1,1)[12]",
      "(0,1,1)(1,1,0)[12]",
      "(1,1,1)(1,1,0)[12]"
    ),
    
    RMSE = c(
      acc_S1[2,"RMSE"],
      acc_S2[2,"RMSE"],
      acc_S3[2,"RMSE"],
      acc_S4[2,"RMSE"],
      acc_S5[2,"RMSE"],
      acc_S6[2,"RMSE"],
      acc_S7[2,"RMSE"],
      acc_S8[2,"RMSE"],
      acc_S9[2,"RMSE"],
      acc_S10[2,"RMSE"],
      acc_S11[2,"RMSE"],
      acc_S12[2,"RMSE"],
      acc_S13[2,"RMSE"],
      acc_S14[2,"RMSE"]
    ),
    
    MAPE = c(
      acc_S1[2,"MAPE"],
      acc_S2[2,"MAPE"],
      acc_S3[2,"MAPE"],
      acc_S4[2,"MAPE"],
      acc_S5[2,"MAPE"],
      acc_S6[2,"MAPE"],
      acc_S7[2,"MAPE"],
      acc_S8[2,"MAPE"],
      acc_S9[2,"MAPE"],
      acc_S10[2,"MAPE"],
      acc_S11[2,"MAPE"],
      acc_S12[2,"MAPE"],
      acc_S13[2,"MAPE"],
      acc_S14[2,"MAPE"]
    )
  )
# Sort by RMSE
error_S_sorted <- error_S[order(error_S$RMSE), ]

error_S_sorted

# ======================
# BEST MODEL
# ======================
best_S <- error_S_sorted[1, ]

best_S

# ======================
# FINAL MODEL
# ======================
final_S <- Arima(train_S_ts,
                 order = c(1,1,1),
                 seasonal = c(1,1,1))

# ======================
# RESIDUAL CHECK
# ======================
checkresiduals(final_S)

# ======================
# FINAL FORECAST
# ======================
fc_S <- forecast(final_S, h=10)

# ======================
# FINAL ACCURACY
# ======================
acc_final_S <- accuracy(fc_S, test_S_ts)

acc_final_S[2, c("RMSE","MAPE")]

# ======================
# COMPARISON TABLE
# ======================
comparison_S <- data.frame(
  Time = format(seq(as.Date("2025-03-01"),
                    by = "month",
                    length.out = 10),
                "%b %Y"),
  
  Actual = as.numeric(test_S_ts),
  
  Forecast = as.numeric(fc_S$mean),
  
  Lower = as.numeric(fc_S$lower[,1]),
  
  Upper = as.numeric(fc_S$upper[,1])
)

comparison_S

# ======================
# PLOT FORECAST
# ======================
plot(fc_S,
     main = "SARIMA Forecast vs Actual - Silver",
     lwd = 2)

forecast_line_S <- ts(
  c(tail(train_S_ts,1),
    as.numeric(fc_S$mean)),
  start = time(train_S_ts)[length(train_S_ts)],
  frequency = 12
)

lines(forecast_line_S,
      col = "blue",
      lwd = 2)

actual_line_S <- ts(
  c(tail(train_S_ts,1),
    as.numeric(test_S_ts)),
  start = time(train_S_ts)[length(train_S_ts)],
  frequency = 12
)

lines(actual_line_S,
      col = "red",
      lwd = 2)

legend("topleft",
       legend = c("Forecast","Actual Test"),
       col = c("blue","red"),
       lty = 1,
       lwd = 2,
       bty = "n")