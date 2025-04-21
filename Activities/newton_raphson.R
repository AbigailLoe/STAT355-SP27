# Newton-Raphson Activity
# Author: Prof. Taylor Okonek
# MATH/STAT 355 

# load relevant libraries
library(dplyr)

data(iris)
x <- iris$Sepal.Length

# Set initial guess 
beta0 <- 0.00001

# Score function
score <- function(x, beta) {
  length(x)/beta - sum(x)
}

# Derivative of score function
score_prime <- function(x, beta) {
  -length(x)/(beta^2)
}

# Function to update guesses
update_guess <- function(x, old_guess) {
  old_guess - score(x, old_guess)/score_prime(x, old_guess)
}

# Run algorithm
current_guess <- beta0
for (i in 1:100) {
  current_guess <- update_guess(x, current_guess)
  print(current_guess)
}


