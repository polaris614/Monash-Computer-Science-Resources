#ETM2100 Week 6 - Generalised Linear Model

#Packages
library(ggplot2)
library(psych)
library(tidyverse)

###############################################################################
#recall how a linear relationship with Poisson data looks like
a <- rpois(50,4)
b <- rnorm(50,5,2)
c <- rexp(50,12)

d <- 5 + 10*a + 0.2*b - 7*c + rnorm(50,0,1)

test <- data.frame(d,a,b,c)
plot(test$a, test$d)

test_model <- lm(d~a+b+c)
summary(test_model)

###############################################################################
#Linear Regression vs Poisson Regression
#DV, predicted values

#Case Study One
# Sample Size
n <- 1000
# Simulate Independent Variables
x1 <- rnorm(n,10,2) # Indep Var 1: Normal (Mean=10, var=2)
x2 <- rbinom(n, size = 1, prob = 0.5) # Indep Var 2: Bernoulli distributed (0 or 1) with p=0.5

# Set "true" coefficients
b0 <- 0.5 # True intercept
b1 <- 0.02 # Coefficient for Indep Var 1
b2 <- -2.0 # Coefficient for Indep Var 2

# Calculate the rate (lambda) for Poisson distribution
# This is the linear predictor; we use exp() to ensure it's positive
lambda <- exp(b0 + b1 * x1 +b2 * x2 )
# Simulate the response variable (count data) from the Poisson distribution
y <- rpois(n, lambda)
# Combine everything into a data frame
sim_data1 <- data.frame(y, x1, x2)

# Compute Logarithm of Y
sim_data1$ly<- log(sim_data1$y)

par(mfrow = c(1,2))  #this code allows you to compare your plots side by side
# Generate a scatterplot
plot(sim_data1$x1, sim_data1$y, main = "Scatterplot - Data from Poisson Regression Smaller", xlab = "X1", ylab = "Y")
plot(sim_data1$x1, sim_data1$ly, main = "Scatterplot - Data from Poisson Regression Smaller", xlab = "X1", ylab = "lnY")

plot(sim_data1$x2, sim_data1$y, main = "Scatterplot - Data from Poisson Regression Smaller", xlab = "X2", ylab = "Y")
plot(sim_data1$x2, sim_data1$ly, main = "Scatterplot - Data from Poisson Regression Smaller", xlab = "X2", ylab = "lnY")

par(mfrow = c(1,1)) #once you are done with comparison, reset them



# Create a histogram with ggplot2: Must use a dataframe
ggplot(data = sim_data1, aes(x = y)) +
  geom_histogram(bins = 10, fill = "yellow", color = "black") +
  labs(title = "Distribution of y Smaller",
       x = "Defects",
       y = "Frequency")

#check summary statistics
describe(sim_data1)

# Fit a Poisson regression model
model1 <- glm(y ~ x1+x2 , family = poisson, data = sim_data1) #glm = generalized linear model

#note that the code uses glm and specifies family = poisson


# Summarize the fitted model
summary(model1)
# Obtain the deviance statistic
deviance_statistic <- summary(model1)$deviance
# Determine degrees of freedom
df <- model1$df.residual
# Calculate p-value
p_value1 <- 1 - pchisq(deviance_statistic, df)
deviance_statistic
p_value1
# Compute MAE
pred <- predict(model1, sim_data1)
actual <- sim_data1$y
MAE1 <- mean(abs(actual - pred))
MAE1

################################################################################
#Case Study Two - Larger Coefficient
# Sample Size
n <- 100
# Simulate Independent Variables
x1 <- rnorm(n,10,2)  # Indep Var 1: Normal (Mean=10, var=2)
x2 <- rbinom(n, size = 1, prob = 0.5)  # Indep Var 2: Bernoulli distributed (0 or 1) with p=0.5
# Set "true" coefficients
b0 <- 0.1  # True intercept
b1 <- 0.2  # Coefficient for Indep Var 1
b2 <- -2.0  # Coefficient for Indep Var 2
# Calculate the rate (lambda) for Poisson distribution
# This is the linear predictor; we use exp() to ensure it's positive
lambda <- exp(b0 + b1 * x1 +b2 * x2 )
# Simulate the response variable (count data) from the Poisson distribution
y <- rpois(n, lambda)
# Combine everything into a data frame
sim_data2 <- data.frame(y, x1, x2)

par(mfrow = c(1,2))
# Generate a scatterplot
plot(sim_data2$x1, sim_data2$y, main = "Scatterplot - Data from Poisson Regression Larger", xlab = "X1", ylab = "Y")
plot(sim_data2$x2, sim_data2$y, main = "Scatterplot - Data from Poisson Regression Larger", xlab = "X2", ylab = "Y")

# Create a histogram with ggplot2: Must use a dataframe
ggplot(data = sim_data2, aes(x = y)) +
  geom_histogram(bins = 10, fill = "darkgreen", color = "black") +
  labs(title = "Distribution of y Larger",
       x = "Defects",
       y = "Frequency")

describe(sim_data2)


# Fit a Poisson regression model
model2 <- glm(y ~ x1+x2 , family = poisson, data = sim_data2)
# Summarize the fitted model
summary(model2)

# Obtain the deviance statistic
deviance_statistic <- summary(model2)$deviance
# Determine degrees of freedom
df <- model2$df.residual
# Calculate p-value
p_value2 <- 1 - pchisq(deviance_statistic, df)
deviance_statistic
p_value2

# Compute MAE
pred <- predict(model2, sim_data2)
actual <- sim_data2$y

MAE2 <- mean(abs(actual - pred))
MAE2

################################################################################
#Case Study 3: MMR data

mmr <- read.csv("MMR.csv")

describe(mmr)

# Create a histogram with ggplot2: Must use a dataframe
ggplot(data = mmr, aes(x = MMR2010)) +
  geom_histogram(bins = 10, fill = "darkblue", color = "black") +
  labs(title = "Distribution of MMR)",
       x = "MMR",
       y = "Frequency")

# Fit a Poisson regression model
mmr_model <- glm(MMR2010 ~ BMI2009Female + FBSFemale2009 + GovtExp2010,
                 family = poisson, data = mmr)
# Summarize the fitted model
summary(mmr_model)

# Obtain the deviance statistic
deviance_statistic <- summary(mmr_model)$deviance
# Determine degrees of freedom
df <- mmr_model$df.residual
# Calculate p-value
p_value <- 1 - pchisq(deviance_statistic, df)
deviance_statistic
p_value

# Compute MAE
pred <- predict(mmr_model, mmr)
actual <- mmr$MMR2010

MAE <- mean(abs(actual - pred))
MAE


####   ALTERNATIVELY    ####
#Original MMR
lm_mmr<- lm(MMR2010 ~ BMI2009Female + FBSFemale2009 + GovtExp2010, data = mmr)

# Print the summary of the model
summary(lm_mmr)
# Compute MAPE
pred <- predict(lm_mmr, mmr)
actual <- mmr$MMR2010

MMR_MAPE <- mean(abs((actual - pred) / actual)) * 100
MMR_MAPE

#Given that the prediction metric is worst off, we utilize the link function
#Take logarithm of MMR (squeeze the y output value into a range)
mmr$logmmr <- log(mmr$MMR2010)
lm_lmmr<- lm(logmmr ~ BMI2009Female + FBSFemale2009 + GovtExp2010, data = mmr)

# Print the summary of the model
summary(lm_lmmr)
# Compute MAPE
pred <- predict(lm_lmmr, mmr)
actual <- mmr$logmmr

LMMR_MAPE <- mean(abs((actual - pred) / actual)) * 100
LMMR_MAPE

#### Further Improvements for data  ####
#Take logarithm of MMR - Remove FBS
mmr$logmmr <- log(mmr$MMR2010)
lm_lmmr<- lm(logmmr ~ BMI2009Female + GovtExp2010, data = mmr)

# Print the summary of the model
summary(lm_lmmr)
# Compute MAPE
pred <- predict(lm_lmmr, mmr)
actual <- mmr$logmmr

LMMR_MAPE <- mean(abs((actual - pred) / actual)) * 100
LMMR_MAPE #Did not improve the model, DO NOT remove the variable


################################################################################
#Case Study 4: Under 5 Mortality Rate
under5 <- read.csv("Under5.csv")

describe(under5)

# Create a histogram with ggplot2: Must use a dataframe
ggplot(data = under5, aes(x = Under52010)) +
  geom_histogram(bins = 10, fill = "orange", color = "black") +
  labs(title = "Distribution of Under5)",
       x = "Under5",
       y = "Frequency")


# Fit a Poisson regression model
under5_model <- glm(Under52010 ~ GovtExp2010 + Polio2010 + Measles2010
                    + Hib32010 + Hepab2010,
                    family = poisson, data = under5)
# Summarize the fitted model
summary(under5_model)

# Obtain the deviance statistic
deviance_statistic <- summary(under5_model)$deviance
# Determine degrees of freedom
df <- under5_model$df.residual
# Calculate p-value
p_value <- 1 - pchisq(deviance_statistic, df)
deviance_statistic
p_value

# Compute MAE
pred <- predict(under5_model, under5)
actual <- under5$Under52010

MAE <- mean(abs(actual - pred))
MAE

#Linear Model for Original Under5 Mortality
lm_under5<- lm(Under52010 ~ GovtExp2010 + Polio2010 + Measles2010
               + Hib32010 + Hepab2010,data = under5)

# Print the summary of the model
summary(lm_under5)
# Compute MAPE
pred <- predict(lm_under5, under5)
actual <- under5$Under52010

U5_MAPE <- mean(abs((actual - pred) / actual)) * 100
U5_MAPE

## Why is there inf?

# Compute MAE
pred <- predict(lm_under5, under5)
actual <- under5$Under52010

MAE <- mean(abs(actual - pred))
MAE

################################################################################
#Case Study 5: Bike Rental Data

hour<- read.csv("hour.csv")

describe(hour)

# Create a histogram with ggplot2: Must use a dataframe
ggplot(data = hour, aes(x = rent_hour)) +
  geom_histogram(bins = 10, fill = "orange", color = "black") +
  labs(title = "Distribution of Hourly # Rentals)",
       x = "Hourly",
       y = "Frequency")

# Fit a Poisson regression model
hour_model <- glm(rent_hour ~ holiday + workingday + temp + hum,
                  family = poisson, data = hour)
# Summarize the fitted model
summary(hour_model)

# Obtain the deviance statistic
deviance_statistic <- summary(hour_model)$deviance
# Determine degrees of freedom
df <- hour_model$df.residual
# Calculate p-value
p_value <- 1 - pchisq(deviance_statistic, df)
deviance_statistic
p_value

# Compute MAE
pred <- predict(hour_model, hour)
actual <- hour$rent_hour

MAE <- mean(abs(actual - pred))
MAE




































































