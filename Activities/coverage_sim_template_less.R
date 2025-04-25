# Coverage Simulation Activity
# Author: Prof. Taylor Okonek
# MATH/STAT 455, Spring 2024

# load relevant libraries
library(dplyr)
library(ggplot2)
library(tidyr)

# Define Relevant Functions

clt <- function(x) {
  lower <- ___
  upper <- ___
  return(c(lower, upper))
}

jeff <- function(x) {
  lower <- qbeta(___, ___, ___)
  upper <- qbeta(___, ___, ___)
  return(c(lower, upper))
}

clop <- function(x) {
  lower <- qbeta(___, ___, ___)
  upper <- qbeta(___, ___, ___)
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
  curr_p <- ___
  curr_n <- ___
  
  # Set up vectors for coverage
  clt_cov <- rep(NA, nsim)
  jeff_cov <- rep(NA, nsim)
  clop_cov <- rep(NA, nsim)
  
  for (j in 1:nsim) {
    # Generate data
    x <- ___
    
    # Construct CIs
    clt_int <- clt(x)
    jeff_int <- jeff(x)
    clop_int <- clop(x)
    
    # Determine whether or not p is in the interval 
    clt_cov[j] <- ___
    jeff_cov[j] <- ___
    clop_cov[j] <- ___
  }
  
  # Calculate coverage and store in results dataframe
  result_df$clt[i] <- ___
  result_df$jeff[i] <- ___
  result_df$clop[i] <- ___
  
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

