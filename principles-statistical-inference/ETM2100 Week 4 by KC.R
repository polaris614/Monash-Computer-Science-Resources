#ETM2100 Week 4 Hypothesis Testing
#Concepts: Size of Test, Power of Test, Dual Mean + Chi Square Hypothesis Test

#Load libraries
library(pwr)
library(tidyverse)

################################################################################
# Set the parameters
set.seed(5)
alpha <- 0.01
population_mean <- 0
population_sd <- 1
sample_size <- 10
num_simulations <- 10000
# Critical value for a two-tailed test
z_critical <- qnorm(1 - alpha/2)
# Simulate num_simulations samples and calculate Z statistics
z_statistics <- replicate(num_simulations, {
  sample_data <- rnorm(sample_size, mean = population_mean, sd = population_sd)
  sample_mean <- mean(sample_data)
  sample_se <- population_sd / sqrt(sample_size)
  z_stat <- (sample_mean - population_mean) / sample_se
  z_stat})
# Calculate the proportion of Z statistics beyond the critical value
p_value_below <- mean(z_statistics <= -z_critical)
p_value_above <- mean(z_statistics >= z_critical)
size_of_test <- p_value_below + p_value_above
# Display the size of the test
size_of_test

#Visualization of the Sampling distribution of z statistic for 10,000 samples
hist(z_statistics, breaks = 100, col = "lightblue", main = "Distribution of Z Statistics, n=30")
abline(v = -z_critical, col = "red", lwd = 2)
abline(v = z_critical, col = "red", lwd = 2)

#Report
#What are the factors that affect size of test?

#################################################################################
#Test for Single Mean
# Set the parameters
set.seed(5)
alpha <- 0.05
population_mean <- 10
population_sd <- 2
sample_size <- 30
num_simulations <- 10000
# Critical value for a two-tailed test
z_critical <- qnorm(1 - alpha/2)
# Simulate num_simulations samples and calculate Z statistics
z_statistics <- replicate(num_simulations, {
  sample_data <- rnorm(sample_size, mean = population_mean, sd = population_sd)
  sample_mean <- mean(sample_data)
  sample_se <- population_sd / sqrt(sample_size)
  z_stat <- (sample_mean - population_mean) / sample_se
  z_stat})
# Calculate the proportion of Z statistics beyond the critical value
p_value_below <- mean(z_statistics <= -z_critical)
p_value_above <- mean(z_statistics >= z_critical)
size_of_test <- p_value_below + p_value_above
# Display the size of the test
size_of_test

#Visualization of the Sampling distribution of z statistic for 10,000 samples
hist(z_statistics, breaks = 100, col = "lightblue", main = "Null Distribution of Z Statistics, n=30")
abline(v = -z_critical, col = "red", lwd = 2)
abline(v = z_critical, col = "red", lwd = 2)

###############################################################################
#Alternative Distribution
# Set the parameters
set.seed(5)
alpha <- 0.05
population_mean <- 12 ## Mean Increased by 2 ##
population_sd <- 2
sample_size <- 30
num_simulations <- 10000

# Critical value for a two-tailed test
z_critical <- qnorm(1 - alpha/2)

# Simulate num_simulations samples and calculate Z statistics
z_statistics <- replicate(num_simulations, {
  sample_data <- rnorm(sample_size, mean = population_mean, sd = population_sd)
  sample_mean <- mean(sample_data)
  sample_se <- population_sd / sqrt(sample_size)
  z_stat <- (sample_mean - population_mean) / sample_se
  z_stat
})

# Calculate the proportion of Z statistics beyond the critical value
p_value_below <- mean(z_statistics <= -z_critical)
p_value_above <- mean(z_statistics >= z_critical)
size_of_test <- p_value_below + p_value_above

# Display the size of the test
size_of_test

#Visualization of the Sampling distribution of z statistic for 10,000 samples
hist(z_statistics, breaks = 100, col = "lightblue", main = "Alternative Distribution of Z Statistics, n=30")
abline(v = -z_critical, col = "red", lwd = 2)
abline(v = z_critical, col = "red", lwd = 2)

##############################################################################
#Simulation Test for Single Mean: Null, ALternative, Size and Power of Test
# Define the parameters for the null and alternative hypothesis
mu0 <- 0    # Null hypothesis mean
mu1 <- 0.2    # Alternative hypothesis mean (for example)
sigma <- 1  # Known standard deviation for both distributions
# Create a sequence of x values
x <- seq(-4, 4, by = 0.01)
# Generate the null hypothesis distribution
null_dist <- dnorm(x, mean = mu0, sd = sigma)
# Generate the alternative hypothesis distribution
alt_dist <- dnorm(x, mean = mu1, sd = sigma)
# Plot the null hypothesis distribution
plot(x, null_dist, type = "l", lwd = 2, col = "blue", ylab = "Density",
     main = "Null and Alternative Distributions,mu0=0,mu1=1,sd=1",
     xlab = "Test Statistic")
# Overlay the alternative hypothesis distribution
lines(x, alt_dist, lwd = 2, col = "red")
# Add a legend
legend("topright", legend = c("Null Distribution", "Alternative Distribution"),
       col = c("blue", "red"), lwd = 2)

################################################################################
# Parameters to vary
n_values <- c(10, 30, 50, 100)
mu1_values <- c(0.2, 0.8, 1, 3)
sigma_values <- c(0.5, 1, 3, 5)

mu0 <- 0
alpha <- 0.05
num_simulations <- 10000

set.seed(123)

results_list <- list()
index <- 1

for (n in n_values) {
  for (mu1 in mu1_values) {
    for (sigma in sigma_values) {
      
      reject_null <- 0
      reject_alt <- 0
      
      for (i in 1:num_simulations) {
        sample_null <- rnorm(n, mu0, sigma)
        if (t.test(sample_null, mu = mu0)$p.value < alpha) {
          reject_null <- reject_null + 1
        }
        
        sample_alt <- rnorm(n, mu1, sigma)
        if (t.test(sample_alt, mu = mu0)$p.value < alpha) {
          reject_alt <- reject_alt + 1
        }
      }
      
      results_list[[index]] <- data.frame(
        n = n,
        mu1 = mu1,
        sigma = sigma,
        size = reject_null / num_simulations,
        power = reject_alt / num_simulations
      )
      
      index <- index + 1
    }
  }
}

results <- do.call(rbind, results_list)
print(results)

#Question
#What affects size of test, pwoer of test?

################################################################################
#Two means test
#mtcars is a dataset available within the R environment

# Load the mtcars dataset
data(mtcars)

# Perform an independent samples t-test
t_test_result <- t.test(mpg ~ am, data = mtcars)

# View the test result
print(t_test_result)

head(mtcars,10) #Check the variables included in mtcars dataset

###########################################
# Generate two samples - Manual Code
set.seed(123)

x <- rnorm(300, mean = 3500, sd = 500)   # Sample 1 - men's salary
y <- rnorm(300, mean = 3350, sd = 100)   # Sample 2 - women's salary

# Perform two-sample t-test
test_result <- t.test(x, y)

# View result
print(test_result)
################################################################################
#Chi Square Test for Independence
# Create a contingency table
observed <- matrix(c(20,15,11,5,12,9,11,6,6), nrow = 3, byrow = TRUE)

# Perform the chi-square test
result <- chisq.test(observed)

# View the test result
print(result)

# Print observed and expected frequencies
cat("Observed frequencies:\n")
print(result$observed)

cat("Expected frequencies:\n")
print(result$expected)

# Create a contingency table
observed <- matrix(c(24, 30, 20, 26), nrow = 1, byrow = TRUE)

# Perform the chi-square test
result <- chisq.test(observed)

# View the test result
print(result)

# Print observed and expected frequencies
cat("Observed frequencies:\n")
print(result$observed)

cat("Expected frequencies:\n")
print(result$expected)

##############################################################################


