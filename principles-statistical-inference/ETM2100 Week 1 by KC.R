# ETM2100
# R preliminaries
#Simulating data from a uniform distribution

#Checkpoint: Do you know the different types of distribution?

# Generate 1000 random numbers between 0 and 1 - From a Uniform Distribution
uniform_data <- runif(1000)

summary(uniform_data)

# Generate 1000 random numbers from a normal distribution with mean 0 and standard deviation 1
snormal_data <- rnorm(1000, mean = 0, sd = 1)

#note that the parameters can be changed too reflect different characteristics.
#in this course, an important skill is to "spot the differences" and outline them

summary(snormal_data)


# Create a data frame directly from simulated data
s_df <- data.frame(
  ID = 1:1000,
  Age = sample(20:50, 1000, replace = TRUE), # Random ages between 20 and 50
  Salary = rnorm(1000, mean = 5000, sd = 50), # Normally distributed salaries
  Gender = sample(c("Male", "Female"), 1000, replace = TRUE)
)

# Use Data from Uniform Distribution
# Create a histogram
hist(uniform_data,
     main = "Histogram Example", # Title of the plot
     xlab = "Values", # Label for the x-axis
     ylab = "Frequency", # Label for the y-axis
     col = "lightblue", # Color of the bars
     border = "black", # Color of the bar borders
     breaks = 10 # Number of bins
)


#Creating Histogram from GGPLOT
install.packages("ggplot2")
library(ggplot2)

#ggplot requires data should be a "data frame" format
ggplot(s_df, aes(x = Salary)) +
  geom_histogram(bins = 10, fill = "darkblue", color = "black", alpha=0.7) +
  labs(title = "Distribution of Salary", x = "Salary", y = "Frequency")

ggplot(s_df, aes(x = Age)) +
  geom_histogram(bins = 10, fill = "cyan", color = "black", alpha=0.7) +
  labs(title = "Distribution of Age", x = "Age", y = "Frequency")

#Describe the population
ggplot(s_df, aes(x = Age)) +
  geom_histogram(bins = 10, fill = "darkblue", color = "black", alpha=0.7) +
  labs(title = "Distribution of Age", x = "Age", y = "Frequency")

ggplot(s_df, aes(x = Salary)) +
  geom_histogram(bins = 10, fill = "green", color = "black", alpha=0.7) +
  labs(title = "Distribution of Salary", x = "Age", y = "Frequency")

summary(s_df)

################################################################################
#Tutorial 1
#Generating Random Samples
# Draw a sample of size 20
# Generate a random sample of 20 elements from a 1000 data points s_df

set.seed(5) # Set the seed to ensure reproducibility

sample20 <- s_df[sample(1:nrow(s_df), size = 20, replace = FALSE),]
#FALSE - without replacement, TRUE-with replacement

# Compute the mean salary
summary(sample20)

# Draw a sample of size 30
# Generate a random sample of 30 elements from a 1000 data points s_df
set.seed(3) # Set the seed to ensure reproducibility
sample30 <- s_df[sample(1:nrow(s_df), size = 30, replace = FALSE),]
#FALSE - without replacement, TRUE-with replacement
# Compute the mean salary of the sample
summary(sample30)


# Draw a sample of size 50
# Generate a random sample of 50 elements from a 1000 data points s_df
set.seed(7) # Set the seed to ensure reproducibility
sample50 <- s_df[sample(1:nrow(s_df), size = 50, replace = FALSE),]
#FALSE - without replacement, TRUE-with replacement
# Compute the mean salary of the sample
summary(sample50)

#Task at hand, discovering Law of Large Numbers
#combined all for easier comparison
# Put population and samples in a list
dfs <- list(
  Population = s_df,
  Sample_1 = sample20,
  Sample_2 = sample30,
  Sample_3 = sample50
)

# Compute summary for Age variable
summary_table <- sapply(dfs, function(df) summary(df$Age))

# there is a $ sign here, meaning: we are focusing on Age variable only
# you can change this 

# Extract population summary
pop_summary <- summary_table[, "Population"]

# Compute % differences from population
pct_diff <- sweep(summary_table, 1, pop_summary, "-") / pop_summary * 100

# Arrange columns
final_table <- cbind(
  Population = summary_table[, "Population"],
  
  Sample1 = summary_table[, "Sample_1"],
  Sample1_PctDiff = pct_diff[, "Sample_1"],
  
  Sample2 = summary_table[, "Sample_2"],
  Sample2_PctDiff = pct_diff[, "Sample_2"],
  
  Sample3 = summary_table[, "Sample_3"],
  Sample3_PctDiff = pct_diff[, "Sample_3"]
)

# 6️⃣ Round for clean display
round(final_table, 2)

#What does Law of Large Number say?



#Sampling Distribution
#When conducting research, you are not the only researcher conducting a particular study
#Say, you collect sample 1, your friend collects sample 2...
#Each of your collected sample will have a mean for one variable
#What happens when we compare these collected mean values? min values? max values?

n_researcher <- 400  # number of researchers who conduct this study
sample_size <- 50  # each of these researchers collected 50 samples


# Mean
# Initialize a vector to store sample means
sample_means <- numeric(n_researcher)

# Draw samples and compute mean for each collected sample
for(i in 1:n_researcher){
  sample_i <- sample(s_df$Salary, sample_size, replace = TRUE)
  sample_means[i] <- mean(sample_i)
}

# sample_means now contains the sampling distribution of the mean
head(sample_means)

hist(sample_means, breaks = 10, col = "skyblue",
     main = "Sampling Distribution of Salary Mean", xlab = "Sample Means")

abline(v = mean(s_df$Salary), col = "red", lwd = 2)



## Median
# Initialize a vector to store sample median
sample_median <- numeric(n_researcher)


# Draw samples and compute mean for each collected sample
for(i in 1:n_researcher){
  sample_i <- sample(s_df$Salary, sample_size, replace = TRUE)
  sample_median[i] <- median(sample_i)
}

# sample_means now contains the sampling distribution of the mean
head(sample_median)

hist(sample_median, breaks = 10, col = "skyblue",
     main = "Sampling Distribution of Salary Median", xlab = "Sample Median")

abline(v = median(s_df$Salary), col = "red", lwd = 2)


###############################################################################
#Create a new s_df_2
s_df_2 <- data.frame(
  ID = 1:1000,
  Age = sample(20:50, 1000, replace = TRUE), # Random ages between 20 and 50
  Salary = rnorm(1000, mean = 5000, sd = 50), # Normally distributed salaries
  TimetoPromotion = rexp(1000, rate = 1/18), #time taken to being promote, exp dist
  Gender = sample(c("Male", "Female"), 1000, replace = TRUE)
)

#TimetoPromotion's rate is 1/18, meaning, one person need to wait 1.5 years before
#promotion. 18 here is 18 months.

summary(s_df_2)
par(mfrow = c(1,1)) #display 1 histogram

hist(s_df_2$TimetoPromotion,
     breaks = 10,
     col = "lightgreen",
     main = "Histogram of Time to Promotion",
     xlab = "Months")

#We observe for Age variable, the variable with a uniform distribution
n_researcher <- 400 
sample_sizes <- c(10, 50, 100, 500) 

sample_means_list <- list()

for(n in sample_sizes){
  sample_means <- numeric(n_researcher)
  
  for(i in 1:n_researcher){
    sample_i <- sample(s_df_2$TimetoPromotion, n, replace = TRUE)
    sample_means[i] <- mean(sample_i)
  }
  
  sample_means_list[[paste0("n_", n)]] <- sample_means
}

## Plot histograms for sample mean collected from different sample sizes
par(mfrow = c(1,4))  # 1 row, 3 columns

for(n in sample_sizes){
  hist(sample_means_list[[paste0("n_", n)]],
       breaks = 10,
       col = "skyblue",
       main = paste("Sample Size =", n),
       xlab = "Sample Means")
  abline(v = mean(s_df_2$TimetoPromotion), col = "red", lwd = 2)
}

#this is the demonstration of central limit theorem
#note the differences between Law of Large Number and Central Limit Theorem



