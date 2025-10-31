if(!require(tidyverse)) install.packages("tidyverse")

library(tidyverse)
options(digits = 3)    # report 3 significant digits


# Assume the distribution of female heights is approximated by a normal distribution 
# with a mean of 64 inches and a standard deviation of 3 inches.
# If we pick a female at random, what is the probability that she is 5 feet or shorter?
# Assign a variable 'female_avg' as the average female height.
female_avg <- 64

# Assign a variable 'female_sd' as the standard deviation for female heights.
female_sd <- 3

# Using variables 'female_avg' and 'female_sd', calculate the probability that a randomly 
# selected female is shorter than 5 feet. Print this value to the console.
pnorm((5*12), female_avg, female_sd)

# --------------------------------------
# Assume the distribution of female heights is approximated by a normal distribution with 
# a mean of 64 inches and a standard deviation of 3 inches.
# If we pick a female at random, what is the probability that she is 6 feet or taller?
# Assign a variable 'female_avg' as the average female height.
female_avg <- 64

# Assign a variable 'female_sd' as the standard deviation for female heights.
female_sd <- 3

# Using variables 'female_avg' and 'female_sd', calculate the probability that a randomly 
# selected female is 6 feet or taller. Print this value to the console.
1-pnorm((6*12), female_avg, female_sd)

# --------------------------------------
# Assume the distribution of female heights is approximated by a normal distribution with 
# a mean of 64 inches and a standard deviation of 3 inches.
#If we pick a female at random, what is the probability that she is between 61 and 67 inches?
# Assign a variable 'female_avg' as the average female height.
female_avg <- 64

# Assign a variable 'female_sd' as the standard deviation for female heights.
female_sd <- 3

# Using variables 'female_avg' and 'female_sd', calculate the probability that a randomly
# selected female is between the desired height range. Print this value to the console.
pnorm(67, female_avg, female_sd) - pnorm(61, female_avg, female_sd)

# --------------------------------------
# Compute the probability that the height of a randomly chosen female is within 1 SD
# from the average height.

# Assign a variable 'female_avg' as the average female height.
female_avg <- 64

# Assign a variable 'female_sd' as the standard deviation for female heights.
female_sd <- 3

# To a variable named 'taller', assign the value of a height that is one SD taller than average.
taller <- female_avg + female_sd

# To a variable named 'shorter', assign the value of a height that is one SD shorter than average.
shorter <- female_avg - female_sd

# Calculate the probability that a randomly selected female is between the desired height range. 
# Print this value to the console.
pnorm(taller, female_avg, female_sd) - pnorm(shorter, female_avg, female_sd) 

# --------------------------------------
# Imagine the distribution of male adults is approximately normal with an expected value 
# of 69 inches and a standard deviation of 3 inches.
#How tall is a male in the 99th percentile?
# Assign a variable 'male_avg' as the average male height.
male_avg <- 69

# Assign a variable 'male_sd' as the standard deviation for male heights.
male_sd <- 3

# Determine the height of a man in the 99th percentile of the distribution.
qnorm(0.99, male_avg, male_sd)


