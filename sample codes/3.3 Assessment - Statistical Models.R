if(!require(dslabs)) install.packages("dslabs")
if(!require(tidyverse)) install.packages("tidyverse")

library(dslabs)
library(tidyverse)

data(heights)

# For now, consider x to be the heights of all males in the data set. Mathematically speaking,
# x is our population. Using the urn analogy, we have an urn with the values of x in it.
# What are the population average and standard deviation of our population?

# Make a vector of heights from all males in the population
x <- heights %>% 
  filter(sex == "Male") %>%
  .$height

# Calculate the population average. Print this value to the console.
gemiddelde_lengte <- mean(x)
gemiddelde_lengte

# Calculate the population standard deviation. Print this value to the console.
standaard_deviatie <- sd(x)
standaard_deviatie

# Use the `set.seed` function to make sure your answer matches the expected result after random sampling
set.seed(1)

# Define `N` as the number of people measured
N <- 50

# Define `X` as a random sample from our population `x`
X <- sample(x, N, replace = TRUE)
X

# Calculate the sample average. Print this value to the console.
mu <- mean(X)
mu

# Calculate the sample standard deviation. Print this value to the console.
sigma <- sd(X)
sigma

#----------------------------
# Construct a 95% confidence interval for the population average based on our sample. 
# Save the lower and then the upper confidence interval to a variable called `ci`.
# Use the `set.seed` function to make sure your answer matches the expected result after random sampling
set.seed(1)

# Define `N` as the number of people measured
N <- 50

# Define `X` as a random sample from our population `x`
X <- sample(x, N, replace = TRUE)

# Define `se` as the standard error of the estimate. Print this value to the console.
X_hat <- mean(X)
se <- sd(X)/sqrt(N)
se

# Construct a 95% confidence interval for the population average based on our sample. 
# Save the lower and then the upper confidence interval to a variable called `ci`.
ci <- c(qnorm(0.025, X_hat, se), qnorm(0.975, X_hat, se))
ci

#----------------------------
# Now run a Monte Carlo simulation in which you compute 10,000 confidence intervals as you have just done.

# Define `mu` as the population average
mu <- mean(x)

# Use the `set.seed` function to make sure your answer matches the expected result after random sampling
set.seed(1)

# Define `N` as the number of people measured
N <- 50

# Define `B` as the number of times to run the model
B <- 10000

# Define an object `res` that contains a logical vector for simulated intervals that contain mu
res <- replicate(B, {
  X <- sample(x, N, replace = TRUE)
  se <- sd(X) / sqrt(N)
  interval <- c(qnorm(0.025, mean(X), se) , qnorm(0.975, mean(X), se))
  between(mu, interval[1], interval[2])
})

# Calculate the proportion of results in `res` that include mu. Print this value to the console.
mean(res)

# In this section, we used visualization to motivate the presence of pollster bias in election polls.
# Here we will examine that bias more rigorously. Lets consider two pollsters that conducted 
# daily polls and look at national polls for the month before the election.
# Is there a poll bias? Make a plot of the spreads for each poll.

# These lines of code filter for the polls we want and calculate the spreads
polls <- polls_us_election_2016 %>% 
  filter(pollster %in% c("Rasmussen Reports/Pulse Opinion Research","The Times-Picayune/Lucid") &
           enddate >= "2016-10-15" &
           state == "U.S.") %>% 
  mutate(spread = rawpoll_clinton/100 - rawpoll_trump/100) 

# Make a boxplot with points of the spread for each pollster
polls %>% 
  ggplot(aes(pollster, spread)) + 
  geom_boxplot() + 
  geom_point()


