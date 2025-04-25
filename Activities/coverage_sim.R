# Coverage Simulation Activity
# Author: Prof. Taylor Okonek
# MATH/STAT 455, Spring 2024

# load relevant libraries
library(dplyr)
library(ggplot2)
library(tidyr)

# Define Relevant Functions

clt <- function(x) {
  lower <- mean(x) - 1.96 * sqrt(mean(x) * (1 - mean(x))/length(x))
  upper <- mean(x) + 1.96 * sqrt(mean(x) * (1 - mean(x))/length(x))
  return(c(lower, upper))
}

jeff <- function(x) {
  lower <- qbeta(0.025, sum(x) + 1/2, length(x) - sum(x) + 1/2)
  upper <- qbeta(0.975, sum(x) + 1/2, length(x) - sum(x) + 1/2)
  return(c(lower, upper))
}

clop <- function(x) {
  lower <- qbeta(0.025, sum(x), length(x) - sum(x) + 1)
  upper <- qbeta(0.975, sum(x) + 1, length(x) - sum(x))
  return(c(lower, upper))
}

# Generate Simulation Settings

p <- c(0.01, 0.2, 0.5, 0.7, 0.99)
n <- c(10, 30, 100, 500, 1000)

sim_df <- expand.grid(p = p, n = n)

# Set up dataframe to hold simulation results

result_df <- sim_df %>%
  mutate(clt = NA,
         jeff = NA, 
         clop = NA)

# Conduct simulation

nsim <- 1000

for (i in 1:nrow(sim_df)) {
  # Get current simulation settings
  curr_p <- sim_df$p[i]
  curr_n <- sim_df$n[i]
  
  # Set up vectors for coverage
  clt_cov <- rep(NA, nsim)
  jeff_cov <- rep(NA, nsim)
  clop_cov <- rep(NA, nsim)
  
  for (j in 1:nsim) {
    # Generate data
    x <- rbinom(n = curr_n, size = 1, p = curr_p)
    
    # Construct CIs
    clt_int <- clt(x)
    jeff_int <- jeff(x)
    clop_int <- clop(x)
    
    # Determine whether or not p is in the interval 
    clt_cov[j] <- (clt_int[1] <= curr_p) & (clt_int[2] >= curr_p)
    jeff_cov[j] <- (jeff_int[1] <= curr_p) & (jeff_int[2] >= curr_p)
    clop_cov[j] <- (clop_int[1] <= curr_p) & (clop_int[2] >= curr_p)
  }
  
  # Calculate coverage and store in results dataframe
  result_df$clt[i] <- mean(clt_cov)
  result_df$jeff[i] <- mean(jeff_cov)
  result_df$clop[i] <- mean(clop_cov)
  
  # Print (i) so that we know where our code is at
  print(i)
}

# Summary Plot

result_df %>%
  pivot_longer(clt:clop,
               names_to = "Interval",
               values_to = "Coverage") %>%
  ggplot(aes(n, Coverage, col = Interval)) +
  geom_line() +
  geom_point() +
  facet_wrap(~p)

