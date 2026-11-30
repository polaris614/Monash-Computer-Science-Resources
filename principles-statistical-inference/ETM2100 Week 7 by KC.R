###Week 7 EM, Monte Carlo and Bootstrap###
"https://www.youtube.com/watch?v=d3mcuJycJfI"
install.packages("mice")

library(dplyr)
library(tidyverse)
library(psych)
library(ggplot2)
library(mice)
library(boot)

### HANDLING MISSING DATA ###
################################################################################
"Dataset 1"
WHO_MMR <- read.csv("WHO Data_MMR.csv")

describe(WHO_MMR)
"Notice the sample size number is not 194, there are plenty of missing data"

# Create a histogram with ggplot2: Must use a dataframe
ggplot(data = WHO_MMR, aes(x = MMR2010)) +
  geom_histogram(bins = 10, fill = "yellow", color = "black") +
  labs(title = "Distribution of MMR",
       x = "MMR",
       y = "Frequency")

# Load your dataset with missing values
data <- WHO_MMR

# Perform multiple imputations using mice
imputed_data <- mice(data, m = 5, maxit = 50)

# Access the completed datasets
MMR_complete <- complete(imputed_data)

describe(MMR_complete)

"Compare the description of each dataset, notice how sample size,n; mean;
standard deviations etc are very compatible compared to the case where we
replace it with mean/median or when we decided to remove them. We can examine
the performance through a Poisson Regression model."

# Fit a Poisson regression model With Missing Data
mmr_model_miss <- glm(MMR2010 ~ HPost2010+HCenter2010+DHosp2010+Provhosp2010+
                   GovtExp2010+FBSFemale2009+BMI2009Female+Alcohol2010+Water2011+Sanit2011,
                 family = poisson, data = WHO_MMR)
# Summarize the fitted model
summary(mmr_model_miss)

# Obtain the deviance statistic
deviance_statistic <- summary(mmr_model_miss)$deviance
# Determine degrees of freedom
df <- mmr_model_miss$df.residual
# Calculate p-value
p_value <- 1 - pchisq(deviance_statistic, df)
deviance_statistic
p_value #Small p-value means rejecting null hypothesis(Poisson dist.) because 0 < 0.05 -> Your model does NOT fit the data

# Compute MAE
pred <- predict(mmr_model_miss, WHO_MMR)
actual <- WHO_MMR$MMR2010

MAE <- mean(abs(actual - pred), na.rm = TRUE)
MAE

"Recall the reason why we use MAE and not MAPE?"
# -> Some of the actual data equals 0

# Fit a Poisson regression model from Imputed in MMR data alone
mmr_model_5c <- glm(MMR2010 ~ HPost2010+HCenter2010+DHosp2010+Provhosp2010+
                      GovtExp2010+FBSFemale2009+BMI2009Female+Alcohol2010+Water2011+Sanit2011,
                    family = poisson, data = MMR_complete)
# Summarize the fitted model
summary(mmr_model_5c)

# Obtain the deviance statistic
deviance_statistic <- summary(mmr_model_5c)$deviance
# Determine degrees of freedom
df <- mmr_model_5c$df.residual
# Calculate p-value
p_value <- 1 - pchisq(deviance_statistic, df)
deviance_statistic
p_value

# Compute MAE
pred <- predict(mmr_model_5c, MMR_complete)
actual <- MMR_complete$MMR2010

MAE <- mean(abs(actual - pred), na.rm = TRUE)
MAE

# Improvement, applying log function
MMR_complete$logMMR <- log(MMR_complete$MMR2010)

model_link <- lm(logMMR ~ HPost2010+HCenter2010+DHosp2010+Provhosp2010+
                   GovtExp2010+FBSFemale2009+BMI2009Female+Alcohol2010+Water2011+Sanit2011, data = MMR_complete)

summary(model_link)

pred <- predict(model_link, MMR_complete)
actual <- MMR_complete$MMR2010

MAPE <- mean((abs(actual - pred)/actual), na.rm=TRUE)
MAPE

#Further improvement by removing insignificant p-value -> if R squared or MAPE did not improve, keep the initial model

################################################################################
## Bootstrapping ##

#What are the conditions that make Bootstrap SE to be low 
# Simulate Data From Normal Mean=100, SD=20
data <- rnorm(20,mean=100,sd=20) #Sample Size is 20
mean(data)

# Define the statistic function
bootstrap_statistic <- function(data, indices) {
  sample <- data[indices]
  mean(sample)
}

# Perform the bootstrap, R is the number of boostrap replicates
boot_results <- boot(data = data, statistic = bootstrap_statistic, R = 100000)

#Monte Carlo Mean
bs_mean<-mean(boot_results$t)
bs_mean
#Monte Carlo Standard Error
bs_std_error<-sd(boot_results$t)
bs_std_error

# Calculate confidence intervals
boot_summary <- boot.ci(boot_results, type = c("norm", "basic", "perc", "bca"))

# Print the results
print(boot_summary)

"
| Method     | Handles Bias | Handles Skewness | Assumes Normality |
| ---------- | ------------ | ---------------- | ----------------- |
| Normal     | ❌            | ❌                | ✅                 |
| Basic      | ✅ (partial)  | ❌                | ⚠️                |
| Percentile | ❌            | ❌                | ❌                 |
| BCa        | ✅            | ✅                | ❌                 |
  
"

################################################################################
## Simulation ##

set.seed(123)

# Parameter grids
sample_sizes <- c(20, 50, 100)
sds <- c(10, 20, 50)
boot_reps <- c(1000, 3000, 5000)

true_mean <- 100
n_sim <- 150

# Storage
results <- data.frame()

# Statistic functions
mean_stat <- function(data, indices) {
  mean(data[indices])
}

ratio_stat <- function(data, indices) {
  d <- data[indices]
  max(d) / min(d)
}

# Safe CI extractor
get_ci <- function(ci_obj, type) {
  if (is.null(ci_obj[[type]])) return(c(NA, NA))
  ci_obj[[type]][4:5]
}

# Coverage check
cover <- function(ci, true_val) {
  if (any(is.na(ci))) return(NA)
  ci[1] <= true_val && ci[2] >= true_val
}

# Simulation loop
for (n in sample_sizes) {
  for (sd_val in sds) {
    for (R in boot_reps) {
      for (sim in 1:n_sim) {
        
        # Generate data
        data <- rnorm(n, mean = true_mean, sd = sd_val)
        
        # Bootstrap
        boot_mean <- boot(data, mean_stat, R = R)
        boot_ratio <- boot(data, ratio_stat, R = R)
        
        # Estimates
        mean_est <- mean(boot_mean$t)
        ratio_est <- mean(boot_ratio$t)
        
        # Bias & SE
        mean_bias <- mean_est - true_mean
        mean_se <- sd(boot_mean$t)
        ratio_se <- sd(boot_ratio$t)
        
        # CIs (Mean: all 4)
        ci_mean <- tryCatch(
          boot.ci(boot_mean, type = c("norm","basic","perc","bca")),
          error = function(e) NULL
        )
        
        # CIs (Ratio: NO BCa)
        ci_ratio <- tryCatch(
          boot.ci(boot_ratio, type = c("norm","basic","perc")),
          error = function(e) NULL
        )

"Notice that we did not include BCa for the max/min ratio because:
If min(x) is very close to 0 → ratio → ∞
If min(x) changes sign → huge discontinuity
Jackknife samples amplify this instability"
        
        # Extract Mean CIs
        mean_norm  <- get_ci(ci_mean, "norm")
        mean_basic <- get_ci(ci_mean, "basic")
        mean_perc  <- get_ci(ci_mean, "percent")
        mean_bca   <- get_ci(ci_mean, "bca")
        
        # Extract Ratio CIs
        ratio_norm  <- get_ci(ci_ratio, "norm")
        ratio_basic <- get_ci(ci_ratio, "basic")
        ratio_perc  <- get_ci(ci_ratio, "percent")
        
        # Store results
        results <- rbind(results, data.frame(
          n = n,
          sd = sd_val,
          R = R,
          
          # Mean
          mean_est = mean_est,
          mean_bias = mean_bias,
          mean_se = mean_se,
          
          mean_norm_l = mean_norm[1],
          mean_norm_u = mean_norm[2],
          mean_basic_l = mean_basic[1],
          mean_basic_u = mean_basic[2],
          mean_perc_l = mean_perc[1],
          mean_perc_u = mean_perc[2],
          mean_bca_l = mean_bca[1],
          mean_bca_u = mean_bca[2],
          
          mean_norm_cover = cover(mean_norm, true_mean),
          mean_basic_cover = cover(mean_basic, true_mean),
          mean_perc_cover = cover(mean_perc, true_mean),
          mean_bca_cover = cover(mean_bca, true_mean),
          
          # Ratio
          ratio_est = ratio_est,
          ratio_se = ratio_se,
          
          ratio_norm_l = ratio_norm[1],
          ratio_norm_u = ratio_norm[2],
          ratio_basic_l = ratio_basic[1],
          ratio_basic_u = ratio_basic[2],
          ratio_perc_l = ratio_perc[1],
          ratio_perc_u = ratio_perc[2]
        ))
      }
    }
  }
}

### Result Summary for Mean Values
mean_summary <- results %>%
  group_by(n, sd, R) %>%
  summarise(
    mean_est = mean(mean_est, na.rm = TRUE),
    mean_bias = mean(mean_bias, na.rm = TRUE),
    mean_se = mean(mean_se, na.rm = TRUE),
    
    # Normal CI
    norm_l = mean(mean_norm_l, na.rm = TRUE),
    norm_u = mean(mean_norm_u, na.rm = TRUE),
    norm_cov = mean(mean_norm_cover, na.rm = TRUE),
    
    # Basic CI
    basic_l = mean(mean_basic_l, na.rm = TRUE),
    basic_u = mean(mean_basic_u, na.rm = TRUE),
    basic_cov = mean(mean_basic_cover, na.rm = TRUE),
    
    # Percentile CI
    perc_l = mean(mean_perc_l, na.rm = TRUE),
    perc_u = mean(mean_perc_u, na.rm = TRUE),
    perc_cov = mean(mean_perc_cover, na.rm = TRUE),
    
    # BCa CI
    bca_l = mean(mean_bca_l, na.rm = TRUE),
    bca_u = mean(mean_bca_u, na.rm = TRUE),
    bca_cov = mean(mean_bca_cover, na.rm = TRUE),
    
    .groups = "drop"
  )

View(mean_summary)

### Result summary for ratio
ratio_summary <- results %>%
  group_by(n, sd, R) %>%
  summarise(
    ratio_est = mean(ratio_est, na.rm = TRUE),
    ratio_se = mean(ratio_se, na.rm = TRUE),
    
    # Normal CI
    norm_l = mean(ratio_norm_l, na.rm = TRUE),
    norm_u = mean(ratio_norm_u, na.rm = TRUE),
    
    # Basic CI
    basic_l = mean(ratio_basic_l, na.rm = TRUE),
    basic_u = mean(ratio_basic_u, na.rm = TRUE),
    
    # Percentile CI
    perc_l = mean(ratio_perc_l, na.rm = TRUE),
    perc_u = mean(ratio_perc_u, na.rm = TRUE),
    
    .groups = "drop"
  )

View(ratio_summary)

#################################################################################
### Simulation for Poisson Distribution ###
set.seed(123)

# Parameter grids
sample_sizes <- c(20, 50, 100)
lambdas <- c(3, 8, 20)
boot_reps <- c(1000, 3000, 6000)

n_sim <- 150  # Monte Carlo repetitions

results <- data.frame()

# Statistic: Poisson mean
mean_stat <- function(data, indices) {
  mean(data[indices])
}

# Safe CI extractor
get_ci <- function(ci_obj, type) {
  if (is.null(ci_obj) || is.null(ci_obj[[type]])) return(c(NA, NA))
  ci <- ci_obj[[type]][4:5]
  if (any(!is.finite(ci))) return(c(NA, NA))
  ci
}

# Coverage function
cover <- function(ci, true_val) {
  if (any(is.na(ci))) return(NA)
  ci[1] <= true_val && ci[2] >= true_val
}

for (n in sample_sizes) {
  for (lambda in lambdas) {
    for (R in boot_reps) {
      
      for (sim in 1:n_sim) {
        
        # Generate Poisson data
        data <- rpois(n, lambda = lambda)
        
        # Bootstrap
        boot_obj <- boot(data, statistic = mean_stat, R = R)
        
        # If bootstrap failed, skip safely
        if (any(!is.finite(boot_obj$t))) next
        
        # Estimate
        est <- mean(boot_obj$t)
        bias <- est - lambda
        se <- sd(boot_obj$t)
        
        # Confidence intervals
        ci <- tryCatch(
          boot.ci(boot_obj, type = c("norm","basic","perc","bca")),
          error = function(e) NULL
        )
        
        norm_ci  <- get_ci(ci, "norm")
        basic_ci <- get_ci(ci, "basic")
        perc_ci  <- get_ci(ci, "percent")
        bca_ci   <- get_ci(ci, "bca")
        
        results <- rbind(results, data.frame(
          n = n,
          lambda = lambda,
          R = R,
          
          est = est,
          bias = bias,
          se = se,
          
          norm_l = norm_ci[1], norm_u = norm_ci[2],
          basic_l = basic_ci[1], basic_u = basic_ci[2],
          perc_l = perc_ci[1], perc_u = perc_ci[2],
          bca_l = bca_ci[1], bca_u = bca_ci[2],
          
          norm_cover = cover(norm_ci, lambda),
          basic_cover = cover(basic_ci, lambda),
          perc_cover = cover(perc_ci, lambda),
          bca_cover = cover(bca_ci, lambda)
        ))
      }
    }
  }
}

poisson_summary <- results %>%
  group_by(n, lambda, R) %>%
  summarise(
    bias = mean(bias, na.rm = TRUE),
    se = mean(se, na.rm = TRUE),
    
    norm_cov = mean(norm_cover, na.rm = TRUE),
    basic_cov = mean(basic_cover, na.rm = TRUE),
    perc_cov = mean(perc_cover, na.rm = TRUE),
    bca_cov = mean(bca_cover, na.rm = TRUE),
    
    norm_width = mean(norm_u - norm_l, na.rm = TRUE),
    basic_width = mean(basic_u - basic_l, na.rm = TRUE),
    perc_width = mean(perc_u - perc_l, na.rm = TRUE),
    bca_width = mean(bca_u - bca_l, na.rm = TRUE),
    
    .groups = "drop"
  )

View(poisson_summary)

################################################################################
## Bootstrap and Regression ##
productivity <- read.csv("productivity.csv")

str(productivity)

prod <- lm(actual_productivity ~ team_no+targeted_productivity+smv+
             over_time+incentive+idle_time+idle_men+no_of_workers, data=productivity)
summary(prod)

# Compute MAPE
pred <- predict(prod, productivity) #First Argument is model name, Second Argument is Filename
actual <- productivity$actual_productivity

PROD_MAPE <- mean(abs((actual - pred) / actual)) * 100
PROD_MAPE

# From linear regression model
prod <- lm(actual_productivity ~ team_no+targeted_productivity+smv+
             over_time+incentive+idle_time+idle_men+no_of_style_change+no_of_workers, data=productivity)

# Create a function for bootstrap resampling
boot_func <- function(productivity, indices) {
  fit <- lm(actual_productivity ~ team_no+targeted_productivity+smv+
              over_time+incentive+idle_time+idle_men+no_of_style_change+no_of_workers,
            data=productivity[indices, ])
  return(coef(fit))
}

# Run the bootstrap procedure
boot_prod <- boot(data = productivity, statistic = boot_func, R = 1000) # R is number of bootstrap replicates

# View the bootstrap results
print(boot_prod)

### Codes from Colab
# Calculate confidence intervals
boot_ci_prod <- boot.ci(boot_prod, type = c("norm", "perc"))
### Unfortunately this only display the CI for intercept only
### To get the CI for every estimated coefficients...

# Get coefficient names from original model (NOT bootstrap object)
coef_names <- names(boot_prod$t0)

ci_table <- data.frame(
  variable = coef_names,
  estimate = boot_prod$t0,
  norm_lower = NA,
  norm_upper = NA,
  perc_lower = NA,
  perc_upper = NA
)

for (i in seq_along(coef_names)) {
  
  ci <- boot.ci(boot_prod, type = c("norm", "perc"), index = i)
  
  ci_table[i, "norm_lower"] <- ci$norm[2]
  ci_table[i, "norm_upper"] <- ci$norm[3]
  
  ci_table[i, "perc_lower"] <- ci$percent[4]
  ci_table[i, "perc_upper"] <- ci$percent[5]
}

ci_table