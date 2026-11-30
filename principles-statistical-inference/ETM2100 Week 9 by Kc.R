"Week 9 ETM2100 High Dimensional Data"

library(car)
library(psych)
library(ggplot2)
library(pls)
library(glmnet)

"Curse of Dimensionality"

################################################################################
# Case 1, 5 variables and n = 30 #

# Generate random x's n=30
x1 <- rnorm(30, mean = 10, sd = 2)
x2 <- rnorm(30, mean = 5, sd = 1)
x3 <- rnorm(30, mean = 100, sd = 2)
x4 <- rpois(30, 3)
x5 <- rpois(30, 5)


# Generate y values based on the linear model
#ϵ_i is from Normal with mean=0, sd=1
y1 <- 5 + 0.5 * x1 + rnorm(30, mean = 0, sd = 1)
y2 <- 5 + 0.5 * x1 + 1 * x2 + rnorm(30, mean = 0, sd = 1)
y3 <- 5 + 0.5 * x1 + 1 * x2 + 0.05 * x3 + rnorm(30, mean = 0, sd = 1) #The coefficient for x3 is too small, the power of test is small, high type II error
y4 <- 5 + 0.5 * x1 + 1 * x2 + 0.05 * x3 - .5 * x4 + rnorm(30, mean = 0, sd = 1)
y5 <- 5 + 0.5 * x1 + 1 * x2 + 0.05 * x3 - .5 * x4 + .6 * x5 + rnorm(30, mean = 0, sd = 1)


# Create a data frame with two variables, x and y
hdd0l <- data.frame(x1,x2,x3,x4,x5,y1,y2,y3,y4,y5)
Model_a1l <- lm(y1 ~ x1, data=hdd0l)
summary(Model_a1l)


Model_a2l <- lm(y2 ~ x1+x2, data=hdd0l)
summary(Model_a2l)


Model_a3l <- lm(y3 ~ x1+x2+x3, data=hdd0l)
summary(Model_a3l)


Model_a41 <- lm(y4 ~ x1+x2+x3+x4, data=hdd0l)
summary(Model_a41)


Model_a51 <- lm(y5 ~ x1+x2+x3+x4+x5, data=hdd0l)
summary(Model_a51)

"Pay attention to the changes of the summary, for R-square, adj R-square,
and significance of coefficients"

"VIF or Variance Inflation Factor is a measurement for multicollinearity.
Remember, when you have sufficiently large amount of variables, the chances
of them being correlated will be higher as well. Besides using scatterplots,
you can also use VIF as an additional check. Typically, we hoped for VIF values
to be less than 5, in some cases less than 10..."


vif(Model_a2l)
vif(Model_a3l)
vif(Model_a41)
vif(Model_a51)

################################################################################
# Case 2, 5 variables and n = 50 #


# Generate random x's n=50
x1 <- rnorm(50, mean = 10, sd = 2)
x2 <- rnorm(50, mean = 5, sd = 1)
x3 <- rnorm(50, mean = 100, sd = 2)
x4 <- rpois(50, 3)
x5 <- rpois(50, 5)

# Generate y values based on the linear model
#ϵ_i is from Normal with mean=0, sd=1
y1 <- 5 + 0.5 * x1 + rnorm(50, mean = 0, sd = 1)
y2 <- 5 + 0.5 * x1 + 1 * x2 + rnorm(50, mean = 0, sd = 1)
y3 <- 5 + 0.5 * x1 + 1 * x2 + 0.05 * x3 + rnorm(50, mean = 0, sd = 1)
y4 <- 5 + 0.5 * x1 + 1 * x2 + 0.05 * x3 - .5 * x4 + rnorm(50, mean = 0, sd = 1)
y5 <- 5 + 0.5 * x1 + 1 * x2 + 0.05 * x3 - .5 * x4 + .6 * x5 + rnorm(50, mean = 0, sd = 1)

# Create a data frame with two variables, x and y
hdd02 <- data.frame(x1, x2,x3,x4,x5,y1,y2,y3,y4,y5)

Model_a21 <- lm(y1 ~ x1, data=hdd02)
summary(Model_a21)


Model_a22 <- lm(y2 ~ x1+x2, data=hdd02)
summary(Model_a22)


Model_a23 <- lm(y3 ~ x1+x2+x3, data=hdd02)
summary(Model_a23)


Model_a24 <- lm(y4 ~ x1+x2+x3+x4, data=hdd02)
summary(Model_a24)


Model_a25 <- lm(y5 ~ x1+x2+x3+x4+x5, data=hdd02)
summary(Model_a25)

"Pay attention to the changes of the summary, for R-square, adj R-square,
and significance of coefficients"

vif(Model_a22)
vif(Model_a23)
vif(Model_a24)
vif(Model_a25)


################################################################################
# Case 3, 15 variables and n = 30 #

# Generate random x's n=30
x1 <- rnorm(30, mean = 10, sd = 2)
x2 <- rnorm(30, mean = 5, sd = 1)
x3 <- rnorm(30, mean = 100, sd = 2)
x4 <- rnorm(30, mean = 50, sd = 5)
x5 <- rnorm(30, mean = 50, sd = 10)
x6 <- runif(30, min = 5, max = 10)
x7 <- runif(30, min = 7, max = 15)
x8 <- runif(30, min = 50, max = 100)
x9 <- runif(30, min = 5, max = 15)
x10 <- runif(30, min = 25, max = 40)
x11 <- rpois(30, 3)
x12 <- rpois(30, 5)
x13 <- rpois(30, 7)
x14 <- rpois(30, 10)
x15 <- rpois(30, 15)
# Generate y values based on the linear model
#ϵ_i is from Normal with mean=0, sd=1
y <- 5 + 0.5 * x1 + 1 * x2 + 0.05 * x3 - .5 * x4 + .6 * x5
- 1.8 * x6 + 1.3 * x7 - 0.1 * x8 + 2.1 * x9+ 0.45 * x10
+ 0.1 * x11 + 1.3 * x12 - 0.9 * x13 - 0.4 * x14 + 1.7 * x15
+ rnorm(30, mean = 0, sd = 1)
# n=30, p=15
# Create a data frame with two variables, x and y
hdd30 <- data.frame(x1, x2,x3,x4,x5,x6,x7,x8,x9,x10,x11,x12,x13,x14,x15,y)


##### OPTIONAL  #####
pairs(hdd30)  ## Too many variables, we are unable to examine them one by one.

# Generate a scatterplot
plot(hdd30$x1, hdd30$y, main = "Scatterplot from HDD30", xlab = "X1", ylab = "Y")
plot(hdd30$x6, hdd30$y, main = "Scatterplot from HDD30", xlab = "X6", ylab = "Y")
plot(hdd30$x11, hdd30$y, main = "Scatterplot from HDD30", xlab = "X11", ylab = "Y")
plot(hdd30$x1, hdd30$x2, main = "Scatterplot from HDD30", xlab = "X1", ylab = "X2")
plot(hdd30$x1, hdd30$x6, main = "Scatterplot from HDD30", xlab = "X1", ylab = "X6")
plot(hdd30$x1, hdd30$x11, main = "Scatterplot from HDD30", xlab = "X1", ylab = "X11")
plot(hdd30$x6, hdd30$x11, main = "Scatterplot from HDD30", xlab = "X6", ylab = "X11")
plot(hdd30$x1, hdd30$x5, main = "Scatterplot from HDD30", xlab = "X1", ylab = "X5")
plot(hdd30$x2, hdd30$x5, main = "Scatterplot from HDD30", xlab = "X2", ylab = "X5")
plot(hdd30$x5, hdd30$x6, main = "Scatterplot from HDD30", xlab = "X5", ylab = "X6")
plot(hdd30$x5, hdd30$x7, main = "Scatterplot from HDD30", xlab = "X5", ylab = "X7")
plot(hdd30$x5, hdd30$x11, main = "Scatterplot from HDD30", xlab = "X5", ylab = "X11")
plot(hdd30$x5, hdd30$x12, main = "Scatterplot from HDD30", xlab = "X5", ylab = "X12")

##### OPTIONAL  #####

#Include all 15 x's with n=30
Model30 <- lm(y ~ x1+x2+x3+x4+x5+x6+x7+x8+x9+x10+x11+x12+x13+x14+x15, data=hdd30)
summary(Model30)

"What did you observe within the summary? Check R-square, adj-R-square, and
some of the significance values. Compare them with Case 1 and Case 2, also
recall the Power of Test."

vif <- vif(Model30)
vif


#Include all x's except x5 n=30
Model30a <- lm(y ~ x1+x2+x3+x4+x6+x7+x8+x9+x10+x11+x12+x13+x14+x15, data=hdd30)
summary(Model30a)

# VIF
vif <- vif(Model30a)
vif

################################################################################
# Case 4, 15 variables and n = 500 #

# Generate random x's n=50
x1 <- rnorm(500, mean = 10, sd = 2)
x2 <- rnorm(500, mean = 5, sd = 1)
x3 <- rnorm(500, mean = 100, sd = 2)
x4 <- rnorm(500, mean = 50, sd = 5)
x5 <- rnorm(500, mean = 50, sd = 10)
x6 <- runif(500, min = 5, max = 10)
x7 <- runif(500, min = 7, max = 15)
x8 <- runif(500, min = 50, max = 100)
x9 <- runif(500, min = 5, max = 15)
x10 <- runif(500, min = 25, max = 40)
x11 <- rpois(500, 3)
x12 <- rpois(500, 5)
x13 <- rpois(500, 7)
x14 <- rpois(500, 10)
x15 <- rpois(500, 15)

# Generate y values based on the linear model
#ϵ_i is from Normal with mean=0, sd=1
y <- 5 + 0.5 * x1 + 1 * x2 + 0.05 * x3 - .5 * x4 + .6 * x5
- 1.8 * x6 + 1.3 * x7 - 0.1 * x8 + 2.1 * x9+ 0.45 * x10
+ 0.1 * x11 + 1.3 * x12 - 0.9 * x13 - 0.4 * x14 + 1.7 * x15
+ rnorm(500, mean = 0, sd = 1)


# Create a data frame with two variables, x and y
hdd500 <- data.frame(x1, x2,x3,x4,x5,x6,x7,x8,x9,x10,x11,x12,x13,x14,x15,y)
describe(hdd500)


# Create a histogram for Y
ggplot(data = hdd500, aes(x = y)) +
  geom_histogram(bins = 10, fill = "skyblue", color = "black") +
  labs(title = "Distribution of Dep Var HDD1",
       x = "Dep Var",
       y = "Frequency")

corr <- cor(hdd500)
print(corr)


#Scatterplot Matrix
pairs(hdd500)


#Include all 15 x's with n=50
Model500 <- lm(y ~ x1+x2+x3+x4+x5+x6+x7+x8+x9+x10+x11+x12+x13+x14+x15, data=hdd500)

summary(Model500)
#y <- 5 + 0.5 * x1 + 1 * x2 + 0.05 * x3 - .5 * x4 + .6 * x5
# - 1.8 * x6 + 1.3 * x7 - 0.1 * x8 + 2.1 * x9+ 0.45 * x10
# + 0.1 * x11 + 1.3 * x12 - 0.9 * x13 - 0.4 * x14 + 1.7 * x15
# + rnorm(50, mean = 0, sd = 1)

# VIF
vif <- vif(Model500)
vif

# CV per column
cv_hdd500 <- sapply(hdd500, function(x) sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE))
cv_hdd500_percent <- cv_hdd500 * 100 # in %
cv_hdd500_percent

########################### PARTIAL MODEL ######################################
#Remove all except x1-x4
Model510 <- lm(y ~ x1+x2+x3+x4, data=hdd500)
summary(Model510)

# VIF
vif <- vif(Model510)
vif


########################### PARTIAL MODEL ######################################
#Include all x's except x5 n=500
Model520 <- lm(y ~ x1+x2+x3+x4+x6+x7+x8+x9+x10+x11+x12+x13+x14+x15, data=hdd500)
summary(Model520)

# VIF
vif <- vif(Model520)
vif


################################################################################
"Solution - Dimension Reduction Methods"

"PCA = principal component analysis/ factor analysis, the method allows you to examine 
the correlation between variables and it makes an attempt
to group them together/combining those variables"

# Perform PCA, Y is in Column 16
pca <- prcomp(hdd30[, -16], scale = TRUE)
pca

# Retain components explaining 90% of the variance
cum_var <- cumsum(pca$sdev^2) / sum(pca$sdev^2)
num_comp <- which.max(cum_var >= 0.9)
num_comp

"num_comp tells you: In order to explain 90% of the data variation, 10/11 variables is sufficient"

"From the remaining 15 variables, we need to remove until there are X
variables left."

pcr_model <- pcr(y ~ ., data = hdd30, scale = TRUE, validation = "CV", ncomp = num_comp)

head(hdd30,10)

summary(pcr_model)

# Extract coefficients with the Original X's
coef <- coef(pcr_model)
# View coefficients
print(coef)

#y <- 5 + 0.5 * x1 + 1 * x2 + 0.05 * x3 - .5 * x4 + .6 * x5
# - 1.8 * x6 + 1.3 * x7 - 0.1 * x8 + 2.1 * x9+ 0.45 * x10
# + 0.1 * x11 + 1.3 * x12 - 0.9 * x13 - 0.4 * x14 + 1.7 * x15
# + rnorm(50, mean = 0, sd = 1)

"Notice how the coefficients are different from the original"

################################################################################
"Ridge Regression"

# Select predictor variables
predictors <- c("x1", "x2", "x3","x4", "x5", "x6","x7", "x8", "x9","x10", "x11",
                "x12","x13","x14","x15") # Specify the column names of predictor variables
# Define Predictor Matrix
x <- as.matrix(hdd30[predictors])

# Define the response vector
resp <- hdd30$y

# 'x' is predictor matrix and 'resp' is response vector, alpha is mixing parameter, 0 for Ridge Regression
ridge_model <- glmnet(x, resp, alpha = 0)

#Ridge Trace
plot(ridge_model, xvar = "lambda", label = TRUE)

#Determine the optimal value of lamda through cross validation
cv_model <- cv.glmnet(x, resp, alpha = 0)
cv_model

#'x' is predictor matrix and 'resp' is response vector
#alpha is mixing parameter, 0 for Ridge Regression
#lambda is optimal

ridge_model_67 <- glmnet(x, resp, alpha = 0, lambda = .67)
coefficients(ridge_model_67)
################################################################################