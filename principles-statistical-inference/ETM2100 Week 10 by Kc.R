"Week 10 Intro to Time Series Data"

library(psych)
library(fpp2)
library(ggplot2)
library(ggfortify)
library(lmtest)
library(prais)

################################################################################
"Components within time series"

#Note that this is a deviation from the codes available on Moodle#
"fpp2 is a package developed by Rob J. Hyndman, an Australian statistician. He
is also a Monash University Australia Professor. The latest version of the R
package is fpp3. In fpp2 package, there are some built in datasets for
exploration purposes."


" Time Series consist of 3 components, trend, seasonality and noise/randomness.
The components can be additive or multiplicative"

?a10
autoplot(a10) # time plot

# What is observed here?
# "this is a non-linear increasing data
# there is seasonality within the dataset because we can observe a repeating pattern in a fixed time duration
# Also, the height of the pattern is increasing over time, indicating MULTIPLICATIVE seasonality
# there is no cyclical behavior within the data

?eggs
autoplot(eggs)
"Generally, we observe a linearly decreasing trend
Since we dont observe any repeating pattern in a fixed time period,
there is no seasonality within this dataset.
There is also no cyclical behavior within the dataset"

?hsales
autoplot(hsales)

"There is no trend
There is seasonality within the dataset because we can observe a repeating pattern in a fixed time duration
But the heigh of the pattern is uneven over time, we are unsure if it is ADDITIVE or MULTIPLICATIVE
seasonality.

There is cyclical pattern in the dataset because we can observe observe a wavvy pattern that repeats at
an irregular interval"

################################################################################
# Time Series Modelling
"The prominent method for forecasting in time series is through the usage of 
ARIMA modelling. AR - autoregressive, I - Integrated, MA - Moving Average"

set.seed(20)
time <- seq(1, 100, by = 1)
y1 <- arima.sim(model = list(ar = 0.6), n = 100)
y2 <- arima.sim(model = list(ar = -0.6), n = 100)
y3 <- arima.sim(model = list(ar = 0.95), n = 100)
y4 <- arima.sim(model = list(ar = -0.95), n = 100)
y5 <- arima.sim(model = list(ar = 0.01), n = 100)
y6 <- arima.sim(model = list(ar = -0.01), n = 100)
ts1 <- data.frame(time,y1,y2,y3,y4,y5,y6)

#Task: Compare and contrast the graph patterns using timeplot
"When AR coefficient changes from 0.6 to -0.6, we observe that that data has more fluctuation"
"When your AR coefficient moves from 0.01 -> 0.6 -> 0.95, the pattern changes from a random walk/pattern
slowly into a data with pattern/dependent structure"

par(mfrow = c(1, 2))

ggplot(ts1, aes(x = time, y = y1)) +
  geom_line() +
  labs(title = "Time Series Plot for AR=0.6",
       x = "Time",
       y = "Y1")

ggplot(ts1, aes(x = time, y = y2)) +
  geom_line() +
  labs(title = "Time Series Plot for AR=-0.6",
       x = "Time",
       y = "Y2")

ggplot(ts1, aes(x = time, y = y3)) +
  geom_line() +
  labs(title = "Time Series Plot for AR=0.95",
       x = "Time",
       y = "Y3")

ggplot(ts1, aes(x = time, y = y4)) +
  geom_line() +
  labs(title = "Time Series Plot for AR=-0.95",
       x = "Time",
       y = "Y4")

ggplot(ts1, aes(x = time, y = y5)) +
  geom_line() +
  labs(title = "Time Series Plot for AR=0.01",
       x = "Time",
       y = "Y5")

ggplot(ts1, aes(x = time, y = y6)) +
  geom_line() +
  labs(title = "Time Series Plot for AR=-0.01",
       x = "Time",
       y = "Y6")

#Task: Compare and contrast the graph patterns using ACF, autocorrelation function
# Compute ACF
acfy1 <- acf(ts1$y1,lag.max=20, plot=TRUE)
acfy1

acfy2 <- acf(ts1$y2,lag.max=20, plot=TRUE)
acfy2

acfy3 <- acf(ts1$y3,lag.max=20, plot=TRUE)
acfy3

acfy4 <- acf(ts1$y4,lag.max=20, plot=TRUE)
acfy4

acfy5 <- acf(ts1$y5,lag.max=20, plot=TRUE)
acfy5

acfy6 <- acf(ts1$y6,lag.max=20, plot=TRUE)
acfy6

#Task: Compare and contrast the graph patterns using PACF, 
# partial autocorrelation function
# Compute PACF
pacfy1 <- pacf(ts1$y1,lag.max=20, plot=TRUE)
pacfy1

pacfy2 <- pacf(ts1$y2,lag.max=20, plot=TRUE)
pacfy2

pacfy3 <- pacf(ts1$y3,lag.max=20, plot=TRUE)
pacfy3

pacfy4 <- pacf(ts1$y4,lag.max=20, plot=TRUE)
pacfy4

pacfy5 <- pacf(ts1$y5,lag.max=20, plot=TRUE)
pacfy5

pacfy6 <- pacf(ts1$y6,lag.max=20, plot=TRUE)
pacfy6

#Reset Graph Display
par(mfrow = c(1, 1))


################################################################################
# Simulate a time series with an autoregressive structure
set.seed(102)

time <- seq(1, 60, by = 1)

e <- arima.sim(model = list(ar = -0.6), n = 60) #autocorrelated error term, meaning error today is 60% can be explained by error from yesterday

x1 <- rnorm(60, mean = 10, sd = 2)

x2 <-rpois(60,lambda=5)

y <- 2 + .4 * x1 +1.2*x2+e

start_date <- "2020-01-01"
end_date <- "2024-12-31"

acfy <- acf(data1$y,lag.max=20, plot=TRUE)
acfy

pacfy <- pacf(data1$y,lag.max=20, plot=TRUE)
pacfy

acfe <- acf(data1$e,lag.max=20, plot=TRUE)
acfe

pacfe <- pacf(data1$e,lag.max=20, plot=TRUE)
pacfe

######
# Create time plots using ggplot2
ggplot(data1, aes(x = time, y = e)) +
  geom_line() +
  labs(title = "Time Series Plot for Corr Error",
       x = "Time",
       y = "Error Term")


ggplot(data1, aes(x = time, y = y)) +
  geom_line() +
  labs(title = "Time Series Plot for Corr Y",
       x = "Time",
       y = "Y")

data1 <- data.frame(time,e,x1,x2,y)

Model1 <- lm(y ~ x1+x2, data=data1)
summary(Model1)

"if there is serial correlation, OLS tends to underestimate the variance of the beta estimates
This will cause the standard error for beta to become smaller, hence enlarging the test statistics
value causes us to reject our null hypothesis
As a result somethign that is insignificant by nature will be concluded to be significant
in our estimation process - Type 1 error"

#Method 1
# Check if the autocorrelation has been adequately modeled
" The blue dotted indicate the critical value, anything larger is significant"
acf(residuals(Model1))

#Method 2
#Conduct Durbin Watson Test
dwtest(Model1)

### Temporary Solution - Cochranne-Orcutt Procedure
#Estimate the Linear Model via Cochranne-Orcutt Procedure
model_pw <- prais_winsten(y ~ x1+x2, data=data1, index="time")
summary(model_pw)

# Extract the residuals from the corrected model
res <- residuals(model_pw)

# Evaluate the autocorrelation function (ACF) of the residuals
acf(res)

################################################################################
#Application

# Read CSV file into a data frame
GDP <- read.csv("GDP Expanded Malaysia.csv")
GDP$Date2<-GDP$Year

# Convert 'Date2' column to Date type
GDP$Year <- as.Date(as.character(GDP$Date2), format = "%Y")

# Create time plots using ggplot2
ggplot(GDP, aes(x = Year, y = GDP)) +
  geom_line() +
  labs(title = "Time Series Plot for GDP Growth",
       x = "Time",
       y = "GDP Gr")

pairs(GDP)

# Fit a linear model for GDP at Constant Prices
GDPmodel <- lm(GDPConstant~AgeDep+Interest+GCF,data=GDP)
summary(GDPmodel)

#Conduct DW Test
dwtest(GDPmodel)

#Estimate the Linear Model via Cochranne-Orcutt Procedure
GDPmodel_pw <- prais_winsten(GDPConstant~AgeDep+Interest+GCF,data=GDP, index="Year")
summary(GDPmodel_pw)

# Extract the residuals from the corrected model
res1 <- residuals(GDPmodel_pw)

# Evaluate the autocorrelation function (ACF) of the residuals
acf(res1)

####### LINEAR MODEL #######
# Fit a linear model for GDP Growth
GDPmodel1 <- lm(GDP~Urban+FDI+TradeGDP+Exchange,data=GDP)
summary(GDPmodel1)

#Conduct DW Test
dwtest(GDPmodel1)

# Fit a linear model for GDP Per Capita
GDPmodel2 <- lm(GDPPC~AgeDep+GCF,data=GDP)
summary(GDPmodel2)

#Conduct DW Test
dwtest(GDPmodel2)

#Estimate the Linear Model via Cochranne-Orcutt Procedure
GDPmodel2_pw <- prais_winsten(GDPPC~AgeDep+GCF,data=GDP, index="Year")
summary(GDPmodel2_pw)

# Extract the residuals from the corrected model
res2 <- residuals(GDPmodel2_pw)

# Evaluate the autocorrelation function (ACF) of the residuals
acf(res2)
################################################################################