if(!require(dslabs)) install.packages("dslabs")
if(!require(tidyverse)) install.packages("tidyverse")
if(!require(caret)) install.packages("caret")
if(!require(lubridate)) install.packages("lubridate")

library(dslabs)
library(tidyverse)
library(caret)
library(lubridate)

#------ Part 1 ------
# Assume a patient comes into the doctor’s office to test whether they have a particular disease.
# We have a hypothetical population of 1 million individuals with the following conditional probabilities as described below:
# The test is positive 85% of the time when tested on a patient with the disease (high sensitivity)
# The test is negative 90% of the time when tested on a healthy patient (high specificity)
# The disease is prevalent in about 2% of the community P(disease) = 0.02

set.seed(1, sample.kind = "Rounding") # if using R 3.6 or later

disease <- sample(c(0,1), size=1e6, replace=TRUE, prob=c(0.98,0.02))
test <- rep(NA, 1e6)
test[disease==0] <- sample(c(0,1), size=sum(disease==0), replace=TRUE, prob=c(0.90,0.10))
test[disease==1] <- sample(c(0,1), size=sum(disease==1), replace=TRUE, prob=c(0.15, 0.85))

# What is the probability that a test is positive?
mean(test)

# What is the probability that an individual has the disease if the test is negative?
mean(disease[test==0])

# What is the probability that you have the disease if the test is positive? 
mean(disease[test==1]==1)

# If a patient’s test is positive, by how many times does that increase their risk of having the disease?
mean(disease[test==1]==1)/mean(disease==1)

#------ Part 2 ------
data("heights")

heights %>% 
  mutate(height = round(height)) %>%
  group_by(height) %>%
  summarize(p = mean(sex == "Male")) %>%
  qplot(height, p, data =.)

ps <- seq(0, 1, 0.1)
heights %>% 
  mutate(g = cut(height, quantile(height, ps), 
                 include.lowest = TRUE)) %>%
  group_by(g) %>%
  summarize(p = mean(sex == "Male"), height = mean(height)) %>%
  qplot(height, p, data =.)

if(!require(MASS)) install.packages("MASS")
Sigma <- 9*matrix(c(1,0.5,0.5,1), 2, 2)
dat <- MASS::mvrnorm(n = 10000, c(69, 69), Sigma) %>%
  data.frame() %>% setNames(c("x", "y"))

plot(dat)






