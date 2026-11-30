"ETM2100 Week 11"

library(ggplot2)
library(ggfortify)
library(forecast)
library(zoo)

############################################################################
#Generate a White Noise - independent data
set.seed(5)
n <- 365    #If you have daily data, this is approximately 1 year
y <- rnorm(n, mean = 0, sd = 1)  #randomly generated numbers are supposedly independent

plot(y, type = "l", col='blue', main = "Simulated White Noise Data", ylab = "y_t", xlab = "Time")


autoplot(acf(y, plot = FALSE)) + ggtitle("ACF Plot")
autoplot(pacf(y, plot = FALSE)) + ggtitle("PACF Plot")

par(mfrow = c(1, 2))  # side-by-side plots
acf(y, main = "Simulated White Noise Data")
pacf(y, main = "Simulated White Noise Data")

"Recall how ACF and PACF pattern would look like when it is a AR(1) process"

########################################################################
set.seed(6)
n <- 365
phi <- 0.6   # This is the autoregression coefficient ranging from -1 to +1
# If the value is Less than 1 in absolute value, then the time series becomes stationary
y1 <- arima.sim(n = n, list(ar = phi))

plot(y1, type = "l", col="green", main = "Stationary AR(1) +.6 Process", ylab = "y_t", xlab = "Time")
par(mfrow = c(1, 2))  # side-by-side plots
acf(y1, main = "Stationary AR(1) +.6 Process")
pacf(y1, main = "Stationary AR(1) +.6 Process")



set.seed(7)
n <- 365
phi <- -0.6   # This is the autoregression coefficient ranging from -1 to +1
# If the value is Less than 1 in absolute value, then the time series becomes stationary
y2 <- arima.sim(n = n, list(ar = phi))

plot(y2, type = "l", col="orange", main = "Stationary AR(1) -0.6 Process", ylab = "y_t", xlab = "Time")
par(mfrow = c(1, 3))  # side-by-side plots
acf(y2, main = "Stationary AR(1) -0.6 Process")
pacf(y2, main = "Stationary AR(1) -0.6 Process")


set.seed(8)
n <- 365
phi <- 0.1   # This is the autoregression coefficient ranging from -1 to +1
# If the value is Less than 1 in absolute value, then the time series becomes stationary
y3 <- arima.sim(n = n, list(ar = phi))

plot(y3, type = "l", col="green", main = "Stationary AR(1) 0.1 Process", ylab = "y_t", xlab = "Time")
par(mfrow = c(1, 4))  # side-by-side plots
acf(y3, main = "Stationary AR(1) 0.1 Process")
pacf(y3, main = "Stationary AR(1) 0.1 Process")

##############################################################################
"Stationarity"

"Define Stationarity"

set.seed(14)
n <- 365
theta <- 0.6
y4 <- arima.sim(n = n, list(ma = theta))

plot(y4, type = "l", main = "MA(1) 0.6 Process", ylab = "y_t", xlab = "Time")
par(mfrow = c(1, 2))  # side-by-side plots
acf(y4, main = "MA(1) 0.6 Process")
pacf(y4, main = "MA(1) 0.6 Process")

set.seed(14)
n <- 365
theta <- 0.99
y5 <- arima.sim(n = n, list(ma = theta))

plot(y5, type = "l", main = "Near Non-Stationary MA(1) 0.99 Process", ylab = "y_t", xlab = "Time")
par(mfrow = c(1, 2))  # side-by-side plots
acf(y5, main = "Near Non-Stationary MA(1) 0.99 Process")
pacf(y5, main = "Near Non-Stationary MA(1) 0.99 Process")

##############################################################################
"To convert a non-stationary data into a stationary process, we can apply"
"First Differencing"

set.seed(15)
n <- 365
phi <- 0.95
y <- arima.sim(n = n, list(ar = phi))
dy<-diff(y)  #First Differencing

plot(y, type = "l", main = "Near Non-Stationary AR(1) 0.95 Process", ylab = "y_t", xlab = "Time")
par(mfrow = c(1, 2))  # side-by-side plots
acf(y, main = "Near Non-Stationary AR(1) 0.95 Process")
pacf(y, main = "Near Non-Stationary AR(1) 0.95 Process")


plot(dy, type = "l", col="blue",main = "Differenced Near Non-Stationary AR(1) 0.95 Process", ylab = "y_t", xlab = "Time")
par(mfrow = c(1, 2))  # side-by-side plots
acf(dy, main = "Differenced Near Non-Stationary AR(1) 0.95 Process")
pacf(dy, main = "Differenced Near Non-Stationary AR(1) 0.95 Process")


##############################################################################
# AR(1) Process
set.seed(16)
n <- 365
phi <- 0.5
y <- arima.sim(n = n, list(ar = phi))

plot(y, type = "l",col="blue", main = "Stationary AR(1) 0.5 Process", ylab = "y_t", xlab = "Time")

par(mfrow = c(1, 2))  # side-by-side plots
acf(y, main = "Stationary AR(1) 0.5")
pacf(y, main = "Stationary AR(1) 0.5")

fit <- arima(y, order = c(1, 0, 0))  #c(p,d,q), d=0 (stationary, no need for differencing). {d=0, q=0=> AR(1)}

summary(fit) #summarize fit statistics
fit$coef
"We noticed that a AR(1) model was fitted with significant AR(1) coefficient"

"To tell if this is a good model, we need to ensure the model residual
follows a White Noise Process"

par(mfrow = c(1, 2))  # side-by-side plots
acf(residuals(fit)) #acf of the residuals
pacf(residuals(fit)) #pacf of the residuals
Box.test(residuals(fit), lag = 10, type = "Ljung-Box") #test if acd or residuals up to lag 10 are jointly zero

"Since the residuals is a WN process, we can proceed for forecasting"

#forecast the next 30 values
forecast(fit, h = 30)
plot(forecast(fit, h = 30))

##############################################################################
# MA(1) Process

set.seed(17)
n <- 365
theta <- 0.75
y <- arima.sim(n = n, list(ma = theta))

plot(y, type = "l",col="green", main = "Stationary MA(1) 0.75 Process", ylab = "y_t", xlab = "Time")

par(mfrow = c(1, 2))  # side-by-side plots
acf(y, main = "Stationary MA(1) 0.75")
pacf(y, main = "Stationary MA(1) 0.75")

"Notice how the ACF and PACF structure are different from AR(1) process"

fit <- arima(y, order = c(0, 0, 1))  #c(p,d,q), d=0 (stationary, no need for differencing). {d=0, p=0=> MA(1)}
summary(fit) #summarize fit statistics
fit$coef

par(mfrow = c(1, 2))  # side-by-side plots
acf(residuals(fit)) #acf of the residuals
pacf(residuals(fit)) #pacf of the residuals
Box.test(residuals(fit), lag = 10, type = "Ljung-Box") #test if acd or residuals up to lag 10 are jointly zero

#forecast the next 30 values
forecast(fit, h = 30)
plot(forecast(fit, h = 30))

"Why is it that when an AR(1) is estimated instead of a MA(1)
, the coefficient for AR(1) is significant?"
#################################################################################
# AR(4) process

set.seed(18)

# Parameters
n <- 365                    # length of series, e.g., daily for 1 year
phi <- c(0.5, 0.2, -0.7, -0.3)   # AR(4) coefficients

# Simulate AR(4)
y <- arima.sim(n = n, list(ar = phi))

# Plot the series, acf, pacf
plot(y, type = "l", col = "blue", main = "Simulated AR(4) Process",  ylab = "y_t", xlab = "Time")

par(mfrow = c(1, 2))  # side-by-side plots
acf(y, main = "Stationary AR(4)")
pacf(y, main = "Stationary AR(4)")

fit <- arima(y, order = c(4, 0, 0))  #c(p,d,q)
fit
summary(fit) #summarize fit statistics
fit$coef

par(mfrow = c(1, 2))  # side-by-side plots
acf(residuals(fit)) #acf of the residuals
pacf(residuals(fit)) #pacf of the residuals
Box.test(residuals(fit), lag = 10, type = "Ljung-Box") #test if acd or residuals up to lag 10 are jointly zero

#forecast the next 10 values
forecast(fit, h = 30)
plot(forecast(fit, h = 30))


###############################################################################
# MA(4) process

set.seed(18)

# Parameters
n <- 365                    # length of series, e.g., daily for 1 year
phi <- c(0.5, 0.2, -0.7, -0.3)   # AR(4) coefficients

# Simulate MA(4)
y <- arima.sim(n = n, list(ma = phi))

# Plot the series, acf, pacf
plot(y, type = "l", col = "blue", main = "Simulated MA(4) Process",  ylab = "y_t", xlab = "Time")

par(mfrow = c(1, 2))  # side-by-side plots
acf(y, main = "Stationary MA(4)")
pacf(y, main = "Stationary MA(4)")

fit <- arima(y, order = c(0, 0, 4))  #c(p,d,q)
fit
summary(fit) #summarize fit statistics
fit$coef


par(mfrow = c(1, 2))  # side-by-side plots
acf(residuals(fit)) #acf of the residuals
pacf(residuals(fit)) #pacf of the residuals
Box.test(residuals(fit), lag = 10, type = "Ljung-Box") #test if acd or residuals up to lag 10 are jointly zero

#forecast the next 10 values
forecast(fit, h = 30)
plot(forecast(fit, h = 30))


#################################################################################
#Practical 

# Read CSV file
cpi <- read.csv("Food CPI.csv", stringsAsFactors = FALSE)

# Convert 'Date' to yearmon format
cpi$Time <- as.yearmon(cpi$Time, format = "%Y-%m")

#Time Series Object
ts_cpi <- zoo(cpi[, -1], order.by = cpi$Time)

#Examine Timeplot
# Create the plot
ggplot(cpi, aes(x = Time, y = USA)) +
  geom_line(color = "blue") +
  labs(title = "Time Plot for USA Food CPI", x = "Time", y = "USA") +
  theme_minimal()

"Is this stationary?"
"No, because variance is not constant over time"
# Extract USA time series from cpi data
USA <- cpi[, "USA"]

# Plot ACF and PACF
par(mfrow = c(1, 2))  # side-by-side plots
acf(USA, main = "ACF - USA")
pacf(USA, main = "PACF - USA")


# If the time series in nonstationary
d_USA <- diff(USA)


# Create the plot for Original Time Series
plot(USA, main = "Original Time Series Plot", col="blue", ylab = "D_USA", xlab = "Time", type="l")

# Create the plot for First Differenced Series
plot(d_USA, main = "First Differenced Time Series Plot", col="green", ylab = "D_USA", xlab = "Time", type="l")

# Plot ACF and PACF
par(mfrow = c(1, 2))  # side-by-side plots
acf(d_USA, main = "ACF - Diff USA", lag.max = 48)
pacf(d_USA, main = "PACF - Diff USA", lag.max = 48)


USAmodel1 <- Arima(USA,
                   order = c(1, 1, 0))                 # regular ARIMA(p,d,q)

summary(USAmodel1)

checkresiduals(USAmodel1)  # to check autocorrelation of residuals

forecasted <- forecast(USAmodel1, h = 24)
plot(forecasted)

"ARIMA (1,1,0) is already a decent model, but given that this is a monthly
data, and we notice some spikes at seasonal lags, we can further estimate
a SARIMA model"

#############################
# USA data is monthly data (frequency = 12)
USAmodel2 <- Arima(USA,
                   order = c(1, 1, 0),                 # regular ARIMA(p,d,q)
                   seasonal = list(order = c(0, 0, 1), # seasonal ARIMA(P,D,Q)
                                   period = 12))       # s = seasonal frequency

summary(USAmodel2)

checkresiduals(USAmodel2)  # to check autocorrelation of residuals
forecasted2 <- forecast(USAmodel2, h = 24)
plot(forecasted2)

#######################################
# Fit the ARIMA model automatically
USA_auto <- auto.arima(USA)

# View model summary
summary(USA_auto)

checkresiduals(USA_auto)  # to check autocorrelation of residuals
forecasted_a <- forecast(USA_auto, h = 24)
plot(forecasted_a)


USAmodel_forecast <- forecast(USAmodel1, h = 24)
plot(USAmodel_forecast)

# Compare Forecast both models
USA1 <- forecast(USAmodel2, h = 24)
USA2 <- forecast(USA_auto, h = 24)

USA1
USA2

# Plot the first forecast
plot(USA1, main = "Forecast Comparison", col = "blue", xlab = "Time", ylab = "USA")

# Add the second forecast
lines(USA2$mean, col = "red")

# Add confidence intervals (optional)
lines(USA2$lower[,2], col = "red", lty = 2)
lines(USA2$upper[,2], col = "red", lty = 2)

# Legend
legend("topleft",
       legend = c("USA Manual", "USA Auto"),
       col = c("blue", "red"),
       lty = 1, lwd = 2)

################################################################################

"Congratulations, you have reached the end of ETM2100. All the best"