"Week 8 Cross Validation"

library(tidyverse)
library(psych)
library(caret)

"In bootstrap, a sample is already drawn, then we do resampling. In monte
carlo simulation, we assume the population is known (with uncertainty
captured by the error term), then we generate several samples approximate
the idea of drawing several samples (instead of just one) to study the sampling
distribution of the statistics (estimates of the parameters). Bootstrap
resamples are drawn from the same sample, while monte carlo draw several
samples from the assumed population. Bootstrap results to larger errors
compared to Monte Carlo, but know about the population is often not
available, or more difficult to assume."
################################################################################
"Monte Carlo Simulation"

set.seed(1234)

#Specify "true" parameters of the linear model
n<- 100
beta0 <- 2
beta1 <- 3
sigma <- 1

n_sim <- 1000

#Store Estimates
estimates <- matrix(NA, nrow = n_sim, ncol = 2)
colnames(estimates) <- c("Beta0", "Beta1")

for (i in 1:n_sim) {
  
  #generate data
  x <- rnorm(n, 20, 3)
  y <- beta0 + beta1* x + rnorm(n, mean = 0, sd = sigma)
  
  #fit linear model
  fit <- lm(y~x)
  
  #Save parameters
  estimates[i, ] <- coef(fit)
  
}

#convert to data frame
est_df <- as.data.frame(estimates)
View(est_df)
#histograms of parameter estimates

par(mfrow = c(1,2))

hist(est_df$Beta0, main = "Sampling Dist of Intercept",
     xlab = "Intercept Estimates", col = "skyblue", breaks = 20)
abline(v = beta0, col= "red", lwd = 2)

hist(est_df$Beta1, main = "Sampling Dist of Slope",
     xlab = "Slope Estimates", col = "lightgreen", breaks = 20)
abline(v = beta1, col= "red", lwd = 2)

#monte carlo mean and variance estimate
(mc_mean <- colMeans(estimates))
(mc_var <- apply(estimates,2,var))
(mc_se <- sqrt(mc_var/ n_sim))


#### Generate Bootstrap Sample and Estimates ####
set.seed(1234)

x <- rnorm(n, 20, 3)
y <- beta0 + beta1 * x + rnorm(n, mean = 0, sd = sigma)

df <- data.frame(x = x, y = y)

# original fit
orig_fit <- lm(y ~ x, data = df)
orig_coef <- coef(orig_fit)

# bootstrap setup
B <- 1000
n <- nrow(df)

boot_estimate <- matrix(NA, nrow = B, ncol = 2)
colnames(boot_estimate) <- c("Beta0", "Beta1")

# bootstrap loop
for (b in 1:B) {
  
  idx <- sample(seq_len(n), size = n, replace = TRUE)
  boot_data <- df[idx, ]
  
  fit <- lm(y ~ x, data = boot_data)
  
  boot_estimate[b, ] <- coef(fit)
}


boot_df <- as.data.frame(boot_estimate)


#Histograms

hist(boot_df$Beta0, main = "Bootstrap Dist of Intercept",
     xlab = "Intercept Estimates", col = "skyblue", breaks = 20)
abline(v = orig_coef[1], col = "red", lwd = 2)

hist(boot_df$Beta1, main = "Bootstrap Dist of Slope",
     xlab = "Slope Estimates", col = "lightgreen", breaks = 20)
abline(v = orig_coef[2], col = "red", lwd = 2)

#Bootstrap Statistics
boot_mean <- colMeans(boot_estimate)
boot_var  <- apply(boot_estimate, 2, var)
boot_se   <- apply(boot_estimate, 2, sd)

##############################
### Compare the values    ###
comparison_table <- data.frame(
  Parameter = c("Beta0 (Intercept)", "Beta1 (Slope)"),
  
  True_Value = c(beta0, beta1),
  Original_Estimate = as.numeric(orig_coef),
  
  MC_Mean = mc_mean,
  Bootstrap_Mean = boot_mean,
  
  MC_SE = mc_se,
  Bootstrap_SE = boot_se
)



#diff from TRUE value
comparison_table$MC_P_Diff_True <- 100 * (comparison_table$MC_Mean - comparison_table$True_Value) / comparison_table$True_Value
comparison_table$Bootstrap_P_Diff_True <- 100 * (comparison_table$Bootstrap_Mean - comparison_table$True_Value) / comparison_table$True_Value

# % diff between Bootstrap and Monte Carlo
comparison_table$SE_Diff <- 100 * (comparison_table$Bootstrap_SE - comparison_table$MC_SE) / comparison_table$MC_SE


comparison_table_rounded <- comparison_table
comparison_table_rounded[,-1] <- round(comparison_table[,-1], 4)

View(comparison_table_rounded)

par(mfrow = c(1,1))
################################################################################
################################################################################
# Case 1: Ordinary Data - Small sample size

# Specify the parameters for the linear model
b0 <- 2
b1 <- 3

# Generate random x values, n=50, x will come from Normal, mean=10, sd=2
x <- rnorm(50, mean = 10, sd = 2)

# Generate y values based on the linear model (y_i=β_0+β_1 x_i+ϵ_i)
#ϵ_i is from Normal with mean=0, sd=1
y <- b0 + b1 * x + rnorm(50, mean = 0, sd = 1)

# Create a data frame with two variables, x and y
ordinary1 <- data.frame(x, y)

summary(ordinary1)

describe(ordinary1)

# Generate a scatterplot
plot(ordinary1$x, ordinary1$y, main = "Scatterplot from Dataframe", xlab = "X-axis label", ylab = "Y-axis label")

Model1 <- lm(y ~ x, data=ordinary1)
summary(Model1)

# Compute MAPE
pred <- predict(Model1, ordinary1)
actual <- ordinary1$y

MAPE <- mean(abs((actual - pred) / actual)) * 100
MAPE

################################################################################
# Case 2: Ordinary Data - Bigger Sample Size

# Specify the parameters for the linear model
b0 <- 2
b1 <- 3

# Generate random x values, n=5000, x will come from Normal, mean=10, sd=2
x <- rnorm(5000, mean = 15, sd = 2)

# Generate y values based on the linear model (y_i=β_0+β_1 x_i+ϵ_i)
#ϵ_i is from Normal with mean=0, sd=1
y <- b0 + b1 * x + rnorm(5000, mean = 0, sd = 8)

# Create a data frame with two variables, x and y
ordinary2 <- data.frame(x, y)

summary_stats <- summary(ordinary2)
summary_stats

# Generate a scatterplot
plot(ordinary2$x, ordinary2$y, main = "Scatterplot from Dataframe", xlab = "X-axis label", ylab = "Y-axis label")


Model2 <- lm(y ~ x, data=ordinary2)
summary(Model2)

# Compute MAPE
pred <- predict(Model2, ordinary2)
actual <- ordinary2$y

MAPE <- mean(abs((actual - pred) / actual)) * 100
MAPE

"Note that, more data was present but MAPE has fallen?"
################################################################################
# Case 3: Small Sample Size - Large Error Variance

# Specify the parameters for the linear model
b0 <- 2
b1 <- 3

# Generate random x values, n=50, x will come from Normal, mean=10, sd=2
x <- rnorm(50, mean = 10, sd = 2)

# Generate y values based on the linear model (y_i=β_0+β_1 x_i+ϵ_i)
#ϵ_i is from Normal with mean=0, sd=5
y <- b0 + b1 * x + rnorm(50, mean = 0, sd = 5)

# Create a data frame with two variables, x and y
ordinary3 <- data.frame(x, y)

describe(ordinary3)

# Generate a scatterplot
plot(ordinary3$x, ordinary3$y, main = "Scatterplot from Dataframe", xlab = "X-axis label", ylab = "Y-axis label")

Model3 <- lm(y ~ x, data=ordinary3)
summary(Model3)

# Compute MAPE
pred <- predict(Model3, ordinary3)
actual <- ordinary3$y

MAPE <- mean(abs((actual - pred) / actual)) * 100
MAPE

"The MAPE calculated seems to be high compared to case 1, is this logical"
################################################################################
# Case 4: Larger Sample Size - Large Error Variance

# Specify the parameters for the linear model
b0 <- 2
b1 <- 3

# Generate random x values, n=5000, x will come from Normal, mean=10, sd=2
x <- rnorm(5000, mean = 10, sd = 2)

# Generate y values based on the linear model (y_i=β_0+β_1 x_i+ϵ_i)
#ϵ_i is from Normal with mean=0, sd=5
y <- b0 + b1 * x + rnorm(5000, mean = 0, sd = 5)

# Create a data frame with two variables, x and y
ordinary4 <- data.frame(x, y)

describe(ordinary4)

# Generate a scatterplot
plot(ordinary4$x, ordinary4$y, main = "Scatterplot from Dataframe", xlab = "X-axis label", ylab = "Y-axis label")

Model4 <- lm(y ~ x, data=ordinary4)
summary(Model4)

# Compute MAPE
pred <- predict(Model4, ordinary4)
actual <- ordinary4$y

MAPE <- mean(abs((actual - pred) / actual)) * 100
MAPE

################################################################################
# Case 5:Multicollinearity Small Sample Size #
# Set the parameters for the linear model
b0 <- 2
b1 <- 3
b2 <- -.2
b3 <- 1.5

# Generate random x's values
x1 <- rnorm(50, mean = 10, sd = 2)     # 100 random values for x1 from Normal distribution
#with mean 10 and standard deviation 2
x2 <- runif(50)                        # 100 random values for x2 from Uniform distribution (0,1)
x3 <- 2*x2+rnorm(50, mean = 0, sd = .5) # x3 is 2*x2 + ERROR N(0,.25)

# Generate y values based on the linear model
y <- b0 + b1 * x1+ b2 * x2+ b3 * x3 + rnorm(50, mean = 0, sd = 1)  # Simulated y values with error term from N(0,1)
#x1, x2, x3 are correlated by construction

# Create a data frame with x1 x2 x3 and y
data5 <- data.frame(x1,x2,x3,y)

pairs(data5)  #Scatterplot Matrix

Model5 <- lm(y ~ x1+x2+x3, data=data5)
summary(Model5)

# Compute MAPE
pred <- predict(Model5, data5)
actual <- data5$y

MAPE <- mean(abs((actual - pred) / actual)) * 100
MAPE

####   ####    ####    ####    ####
# Set the parameters for the linear model
b0 <- 2
b1 <- 3
b2 <- -.2
b3 <- 1.5

# Generate random x's values
x1 <- rnorm(5000, mean = 10, sd = 2)     # 100 random values for x1 from Normal distribution
#with mean 10 and standard deviation 2
x2 <- runif(5000)                        # 100 random values for x2 from Uniform distribution (0,1)
x3 <- 2*x2+rnorm(5000, mean = 0, sd = .5) # x3 is 2*x2 + ERROR N(0,.25)

# Generate y values based on the linear model
y <- b0 + b1 * x1+ b2 * x2+ b3 * x3 + rnorm(5000, mean = 0, sd = 1)  # Simulated y values with error term from N(0,1)
#x1, x2, x3 are correlated by construction

# Create a data frame with x1 x2 x3 and y
data6 <- data.frame(x1,x2,x3,y)

pairs(data6)  #Scatterplot Matrix

# Slightly difficult to view the pattern? #

correlation_matrix <- cor(data6, method = "spearman", use = "pairwise.complete.obs")
print(correlation_matrix)

Model6 <- lm(y ~ x1+x2+x3, data=data6)
summary(Model6)

# Compute MAPE
pred <- predict(Model6, data6)
actual <- data6$y

MAPE <- mean(abs((actual - pred) / actual)) * 100
MAPE

################################################################################
"Checkpoint: Is large sample size really that good??? What is an 
adequate sample size?"

################################################################################
## Solution: Cross Validation!! ##

ccard <- read.csv("ccard.csv")

ccard1 <- read.csv("ccard1.csv")

ccard2 <- read.csv("ccard2.csv")

"We have 3 datasets here,
ccard is the full dataset with 22118 obs
ccard1 is the partial dataset with 2300 obs
ccard2 is the small dataset with  150 obs"

#### FULL DATASET ####
Model7<-lm(pay ~ limit + bill, data = ccard)
summary(Model7)

# Compute MAPE
pred <- predict(Model7, ccard2)
actual <- ccard$pay

MAPE <- mean(abs((actual - pred) / actual)) * 100
MAPE


#### Large Subset of Full DATASET ####
Model8<-lm(pay ~ limit + bill, data = ccard1)
summary(Model8)

# Compute MAPE
pred <- predict(Model8, ccard1)
actual <- ccard1$pay

MAPE <- mean(abs((actual - pred) / actual)) * 100
MAPE

#### Small Subset of Full DATASET ####
Model9<-lm(pay ~ limit + bill, data = ccard2)
summary(Model9)

# Compute MAPE
pred <- predict(Model9, ccard1)
actual <- ccard2$pay

MAPE <- mean(abs((actual - pred) / actual)) * 100
MAPE

### Notice how the MAPE may reveal additional info
### So far, MAPE becomes higher when variance within error terms is high
### due to OVB, and now another potential explanation stems from having 
### too much dataset...

################################################################################
### Concept of Cross Validation ###
"The establishment of train-validate-test dataset. In this course, we introduce 
K-folds for Cross Validation
"

# Define the model using the 'train' function
model <- train(pay ~ limit + bill, data = ccard, method = "lm")

# Set up cross-validation method using trainControl (10-fold cv)  ######
ctrl <- trainControl(method = "cv", number = 10)

# Train your model using cross-validation
fit <- train(pay ~ limit + bill, data = ccard, method = "lm", trControl = ctrl)

# Access cross-validation results
cv_results <- fit$results
cv_results

#################
# Define the model using the 'train' function
model <- train(pay ~ limit + bill, data = ccard, method = "lm")

# Set up cross-validation method using trainControl (100-fold cv)  #####
ctrl <- trainControl(method = "cv", number = 100)

# Train your model using cross-validation
fit <- train(pay ~ limit + bill, data = ccard, method = "lm", trControl = ctrl)

# Access cross-validation results
cv_results1 <- fit$results
cv_results1

################
Model8<-lm(pay ~ limit + bill, data = ccard1)
summary(Model8)

# Define the model using the 'train' function
model <- train(pay ~ limit + bill, data = ccard1, method = "lm")

# Set up cross-validation method using trainControl (10-fold cv)
ctrl <- trainControl(method = "cv", number = 10)

# Train your model using cross-validation
fit <- train(pay ~ limit + bill, data = ccard1, method = "lm", trControl = ctrl)

# Access cross-validation results
cv_results2 <- fit$results
cv_results2

# Define the model using the 'train' function
model <- train(pay ~ limit + bill, data = ccard1, method = "lm")

# Set up cross-validation method using trainControl (50-fold cv)
ctrl <- trainControl(method = "cv", number = 50)

# Train your model using cross-validation
fit <- train(pay ~ limit + bill, data = ccard1, method = "lm", trControl = ctrl)

# Access cross-validation results
cv_results3 <- fit$results
cv_results3

############
# Define the model using the 'train' function
model <- train(pay ~ limit + bill, data = ccard2, method = "lm")

# Set up cross-validation method using trainControl (5-fold cv)
ctrl <- trainControl(method = "cv", number = 5)

# Train your model using cross-validation
fit <- train(pay ~ limit + bill, data = ccard2, method = "lm", trControl = ctrl)

# Access cross-validation results
cv_results4 <- fit$results
cv_results4

############
# Define the model using the 'train' function
model <- train(pay ~ limit + bill, data = ccard2, method = "lm")

# Set up cross-validation method using trainControl (10-fold cv)
ctrl <- trainControl(method = "cv", number = 10)

# Train your model using cross-validation
fit <- train(pay ~ limit + bill, data = ccard2, method = "lm", trControl = ctrl)

# Access cross-validation results
cv_results5 <- fit$results
cv_results5


###############################
# Extract RMSE values
rmse_values <- data.frame(
  Model = paste0("Model_", 1:6),
  RMSE = c(
    cv_results$RMSE,
    cv_results1$RMSE,
    cv_results2$RMSE,
    cv_results3$RMSE,
    cv_results4$RMSE,
    cv_results5$RMSE
  )
)

View(rmse_values)

################################################################################