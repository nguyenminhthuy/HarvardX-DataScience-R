if(!require(dslabs)) install.packages("dslabs")
if(!require(tidyverse)) install.packages("tidyverse")

library(dslabs)
library(tidyverse)

data("polls_us_election_2016")
# Assume there are only two candidates and construct a 95% confidence interval for the 
# election night proportion p
# Load the data

# Generate an object `polls` that contains data filtered for polls that ended on or after
# October 31, 2016 in the United States
polls <- filter(polls_us_election_2016, enddate >= "2016-10-31" & state == "U.S.")

# How many rows does `polls` contain? Print this value to the console.
nrow(polls)

# Assign the sample size of the first poll in `polls` to a variable called `N`. 
N <- head(polls$samplesize,1)
N

# For the first poll in `polls`, assign the estimated percentage of Clinton voters to 
# a variable called `X_hat`. Print this value to the console.
X_hat <- (head(polls$rawpoll_clinton,1)/100)
X_hat

# Calculate the standard error of `X_hat` and save it to a variable called `se_hat`. 
se_hat <- sqrt(X_hat*(1-X_hat)/N)
se_hat

# Use `qnorm` to calculate the 95% confidence interval for the proportion of Clinton voters.
# Save the lower and then the upper confidence interval to a variable called `ci`.
ci <- c(X_hat - qnorm(0.975)*se_hat, X_hat + qnorm(0.975)*se_hat)
ci

# Create a new object called `pollster_results` that contains columns for pollster name, 
# end date, X_hat, se_hat, lower confidence interval, and upper confidence interval for each poll.
polls <- mutate(polls, 
                X_hat = polls$rawpoll_clinton/100, 
                se_hat = sqrt(X_hat*(1-X_hat)/polls$samplesize), 
                lower = X_hat - qnorm(0.975)*se_hat, 
                upper = X_hat + qnorm(0.975)*se_hat)
pollster_results <- select(polls, pollster, enddate, X_hat, se_hat, lower, upper)
pollster_results

# Add a logical variable called `hit` that indicates whether the actual value exists within 
# the confidence interval of each poll. Summarize the average `hit` result to determine the 
# proportion of polls with confidence intervals include the actual value. Save the result as
# an object called `avg_hit`.
avg_hit <- pollster_results %>% 
  mutate(hit=(lower<0.482 & upper>0.482)) %>% 
  summarize(mean(hit))
avg_hit

# Add a statement to this line of code that will add a new column named `d_hat` to `polls`. 
# The new column should contain the difference in the proportion of voters.
polls <- polls_us_election_2016 %>% 
  filter(enddate >= "2016-10-31" & state == "U.S.")  %>%
  mutate(d_hat = rawpoll_clinton/100 - rawpoll_trump/100)

# Assign the sample size of the first poll in `polls` to a variable called `N`. 
N <- polls$samplesize[1]
N

# Assign the difference `d_hat` of the first poll in `polls` to a variable called `d_hat`. 
d_hat <- polls$d_hat[1]
d_hat

# Assign proportion of votes for Clinton to the variable `X_hat`.
X_hat <- (d_hat+1)/2
X_hat

# Calculate the standard error of the spread and save it to a variable called `se_hat`. 
se_hat <- 2*sqrt(X_hat*(1-X_hat)/N)
se_hat

# Use `qnorm` to calculate the 95% confidence interval for the difference in the proportions
# of voters. Save the lower and then the upper confidence interval to a variable called `ci`.
ci <- c(d_hat - qnorm(0.975)*se_hat, d_hat + qnorm(0.975)*se_hat)
ci

# Add variable called `error` to the object `polls` that contains the difference between 
# d_hat and the actual difference on election day. Then make a plot of the error stratified by pollster.
error <- polls$d_hat - 0.021
polls <- mutate(polls, error)
polls %>% 
  ggplot(aes(x = pollster, y = error)) +
  geom_point() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

# Add variable called `error` to the object `polls` that contains the difference between 
# d_hat and the actual difference on election day. Then make a plot of the error stratified 
# by pollster, but only for pollsters who took 5 or more polls.
polls %>% 
  group_by(pollster) %>% 
  filter(n() >= 5) 





