# Properties of Estimators - Simulation
# Author: Prof. Taylor Okonek
# MATH/STAT 355, Spring 2025

# load relevant libraries
# run install.packages("googlesheets4") if you don't have this package installed!
library(tidyverse)
library(googlesheets4)

# load in data from google docs spreadsheet
# The following code will take you to a google account sign-in page, to ensure 
# you have access to the google sheet! Make you sure you "log-in" with your
# Mac email here, and give the package access to edit/load your google sheets.
gs4_deauth()

# read in every group's sheet, and rbind them together into one dataframe
df_list <- vector(mode = "list", length = 6)
for (i in 2:7) {
  df_list[[i]] <- read_sheet("https://docs.google.com/spreadsheets/d/1ZNIsW874W1rVatGDBc3TXIc0iYXYI0m8nGnY5wX3Deo/edit?usp=sharing",
                             sheet = i)
}
df <- bind_rows(df_list)
df <- df %>% filter(!is.na(Card5))


# Compute Estimates -------------------------------------------------------

# record number of cards in each draw
n <- 5

estimator_df <- df %>%
  pivot_longer(cols = Card1:Card5) %>%
  group_by(DrawNumber) %>%
  summarize(Taylor = max(value),
            Kelsey = 2 * mean(value),
            Brianna = (n+1)/n * max(value),
            Alicia = (n + 2) / (n + 1) * max(value),
            Group1_Estimator = ___,
            Group2_Estimator = ___,
            Group3_Estimator = ___,
            Group4_Estimator = ___,
            Group5_Estimator = ___,
            Group6_Estimator = ___)

# Visualize ---------------------------------------------------------------

estimator_df %>%
  pivot_longer(cols = Taylor:Group6_Estimator, names_to = "Estimator") %>%
  ggplot(aes(value)) +
  geom_histogram(bins = 10, col = "black") +
  facet_wrap(~Estimator) +
  ggtitle("Distributions of Estimators") 

# Compute Properties ------------------------------------------------------

# Surprise! The true N = 37
N <- 37

estimator_df %>% 
  pivot_longer(cols = Taylor:Group6_Estimator, names_to = "Estimator") %>%
  group_by(Estimator) %>%
  summarize(Bias = mean(value) - N,
            Variance = var(value),
            MSE = mean((value - N)^2))

# A more "advanced" simulation... -----------------------------------------

# Pick true value for N
N <- 678

# Pick the number of times to simulate card draws
# Note: the benefit here is that we can make this HUGE (much larger than we
# could just through drawing cards by hand)
number_draws <- 10000

# Pick the number of cards in each "hand" we draw
number_cards_in_hand <- 5

## Simulate data
sim_df <- sample(1:N, size = number_draws * number_cards_in_hand, replace = TRUE) %>%
  matrix(nrow = number_draws) %>%
  as.data.frame() %>%
  mutate(DrawNumber = 1:number_draws)

estimator_df <- sim_df %>%
  pivot_longer(cols = V1:V5) %>%
  group_by(DrawNumber) %>%
  summarize(MOM = 2 * mean(value),
            MLE = max(value),
            UMVUE = (n+1)/n * max(value),
            MSE_minimizer = (n + 2) / (n + 1) * max(value))

## Visualize

estimator_df %>%
  pivot_longer(cols = MOM:MSE_minimizer, names_to = "Estimator") %>%
  ggplot(aes(value)) +
  geom_histogram(bins = 20, col = "black") +
  facet_wrap(~Estimator) +
  ggtitle("Distributions of Estimators")

## Compute Properties 

estimator_df %>% 
  pivot_longer(cols = MOM:MSE_minimizer, names_to = "Estimator") %>%
  group_by(Estimator) %>%
  summarize(Bias = mean(value) - N,
            Variance = var(value),
            MSE = mean((value - N)^2))

