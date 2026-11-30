#Frequentism vs Bayesian
# https://www.youtube.com/watch?v=qJcv7VHwqcA
########################################################################
#R is a software that requires the installation of packages
#if you know the name of the package of interest, you just need to
#install the packages once, and load the packages as libraries
#everytime you use R
########################################################################
#Run these codes once only!!
install.packages("tidyverse")
install.packages("ggplot2")
install.packages("psych")

########################################################################
#Run these codes everytime you load R
library(tidyverse)
library(ggplot2)
library(psych)

########################################################################
#Dataset One
# Generate a population with 2 random variables
# Population Size N=200,000
s_population <- data.frame(
  ID = 1:200000,            #ID is an Index of unit number, consecutive numbers#
  Transact= rpois(200000, lambda=5), # Number of Transactions, a Poisson Random Variable with Mean=5#
  Purchase = rnorm(200000, mean = 75, sd = 6)) #Purchase Amount, Normally distributed#

head(s_population)
summary(s_population)


#Dataset Two
#Loading a csv file into R
#First, you must set the directory
#Go to Session -> Set Working Directory -> Choose Working Directory
#Select the Directory that contains your downloaded file

online <- read.csv("Online Retail.csv")

#Display the names of each variable's description
names(online)

summary(online)


#Recall that ggplot requires data should be a "data frame" format
ggplot(s_population, aes(x = Transact)) +
  geom_histogram(bins = 10, fill = "darkgreen", color = "black", alpha=0.7) +
  labs(title = "Distribution of Number of Transactions (Simulated Population)", x = "No of Transactions", y = "Frequency")

ggplot(s_population, aes(x = Purchase)) +
  geom_histogram(bins = 10, fill = "darkblue", color = "black", alpha=0.7) +
  labs(title = "Distribution of Purchase Amount (Simulated Population)", x = "Purchase Amount", y = "Frequency")


ggplot(online, aes(x = Quantity)) +
  geom_histogram(bins = 10, fill = "lightblue", color = "black", alpha=0.7) +
  labs(title = "Distribution of Quantity Purchased (Online Customers)", x = "Quantity Purchased", y = "Frequency")

ggplot(online, aes(x = UnitPrice)) +
  geom_histogram(bins = 10, fill = "lightgreen", color = "black", alpha=0.7) +
  labs(title = "Distribution of Unit Price (Online Customers)", x = "Unit Price", y = "Frequency")

##Sample Selection
# Draw a random sample from the Dataset: replace=FALSE=>Without Replacement
# replace=TRUE=> With Replacement
s100_wor <- s_population[sample(nrow(s_population), 100, replace = FALSE),]
s20_wor <- s_population[sample(nrow(s_population), 20, replace = TRUE),]

# Print the sampled data
print(s20_wor)

head(s100_wor,5)


#View the first 5 rows of the sample of size 100 from the simulated population s_population
summary(s20_wor)
ggplot(online, aes(x = UnitPrice)) +
  geom_histogram(bins = 10, fill = "lightgreen", color = "black", alpha=0.7) +
  labs(title = "Distribution of Unit Price (Online Customers)", x = "Unit Price", y = "Frequency")
ggplot(s100_wor, aes(x = Transact)) +
  geom_histogram(bins = 10, fill = "lightblue", color = "black", alpha=0.7) +
  labs(title = "Distribution of No Transactions, n=100 fr Simulated Population",
       x = "No of Transactions",
       y = "Frequency")

#Central Limit Theorem Revisit
# Step 1: Generate Data
set.seed(44) # for reproducibility
# Parameters
sample_size <- 10000
num_samples <- 1000
mean <- 10 # For Normal
variance <- 2 #For Normal
# Generate samples from a normal distribution with mean 10 and variance 2
normal_samples <- matrix(rnorm(sample_size * num_samples, mean = mean, sd = sqrt(variance)), nrow = sample_size)
# Step 2: Calculate Sample Means
normal_means <- colMeans(normal_samples)
# Step 3: Plot Histograms
par(mfrow = c(1, 2)) # Set up a 1x2 grid for plotting
# Plot histogram for normal distribution
hist(normal_means, breaks = 30, main = "Normal Distribution", xlab = "Sample Means")
abline(v = mean(normal_means), col = "red", lwd = 2) # Add a vertical line for the population mean
legend("topright", legend = "Population Mean", col = "red", lwd = 2)
# Step 4: Overlay Normal Distribution
# Overlay normal distribution on top of histograms
# Add legend
legend("topright", legend = c("Normal Approximation", "Sample Means"), col = "blue", lwd = 2)
par(mfrow = c(1, 1)) # Reset plotting parameters to default


#Uniform
# Step 1: Generate Data
set.seed(43) # for reproducibility
# Parameters
sample_size <- 10000
num_samples <- 1000
# General Samples from Uniform Distribution (0 to 1)
uniform_samples <- matrix(runif(sample_size * num_samples), nrow = sample_size)
# Step 2: Calculate Sample Means
uniform_means <- colMeans(uniform_samples)
# Step 3: Plot Histograms
par(mfrow = c(1, 2)) # Set up a 1x2 grid for plotting
# Plot histogram for uniform distribution
hist(uniform_means, breaks = 30, main = "Uniform Distribution", xlab = "Sample Means", xlim = c(0, 1))
abline(v = mean(uniform_means), col = "red", lwd = 2) # Add a vertical line for the population mean
legend("topright", legend = "Population Mean", col = "red", lwd = 2)
# Step 4: Overlay Normal Distribution
# Overlay normal distribution on top of histograms
curve(dnorm(x, mean = mean(uniform_means), sd = sd(uniform_means)), add = TRUE, col = "blue")
# Add legend
legend("topright", legend = c("Normal Approximation", "Sample Means"), col = "blue", lwd = 2)
par(mfrow = c(1, 1)) # Reset plotting parameters to default


#Exponential
# Step 1: Generate Data
set.seed(42) # for reproducibility
# Parameters
sample_size <- 20
num_samples <- 1000
rate <- 2 #For exponential distribution
# Generate samples from an exponential distribution rate=2
exp_samples <- matrix(rexp(sample_size * num_samples, rate), nrow = sample_size)
# Step 2: Calculate Sample Means
exp_means <- colMeans(exp_samples)
# Step 3: Plot Histograms
par(mfrow = c(1, 2)) # Set up a 1x2 grid for plotting
# Plot histogram for exponential distribution
hist(exp_means, breaks = 30, main = "Exponential Distribution", xlab = "Sample Means")
abline(v = mean(exp_means), col = "red", lwd = 2) # Add a vertical line for the population mean
# Step 4: Overlay Normal Distribution
# Overlay normal distribution on top of histograms
curve(dnorm(x, mean = mean(exp_means), sd = sd(exp_means)), add = TRUE, col = "blue")
# Add legend
legend("topright", legend = c("Normal Approximation", "Sample Means"), col = "blue", lwd = 2)
par(mfrow = c(1, 1)) # Reset plotting parameters to default
