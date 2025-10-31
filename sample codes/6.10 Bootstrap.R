if(!require(dslabs)) install.packages("dslabs")
if(!require(tidyverse)) install.packages("tidyverse")
if(!require(caret)) install.packages("caret")
if(!require(lubridate)) install.packages("lubridate")
if(!require(purrr)) install.packages("purrr")
if(!require(pdftools)) install.packages("pdftools")
if(!require(broom)) install.packages("broom")
if(!exists("mnist")) mnist <- read_mnist()

library(dslabs)
library(tidyverse)
library(caret)
library(lubridate)
library(purrr)
library(pdftools)

data(mnist_27)
# set.seed(1995) # if R 3.5 or earlier
set.seed(1995, sample.kind="Rounding") # if R 3.6 or later

indexes <- createResample(mnist_27$train$y, 10)

# How many times do 3, 4, and 7 appear in the first resampled index?
sum(indexes[[1]] == 3)
sum(indexes[[1]] == 4)
sum(indexes[[1]] == 7)

# What is the total number of times that 3 appears in all of the resampled indexes?
x = sapply(indexes, function(ind){
    sum(ind == 3)
})
sum(x)

# Generate a random dataset using the following code:
y <- rnorm(100, 0, 1)

#-----------------------------------------
# Estimate the 75th quantile, which we know is qnorm(0.75), with the sample quantile: 
# quantile(y, 0.75).
# Now, set the seed to 1 and perform a Monte Carlo simulation with 10,000 repetitions, 
# generating the random dataset and estimating the 75th quantile each time. What is the
# expected value and standard error of the 75th quantile?

# set.seed(1) # # if R 3.5 or earlier
set.seed(1, sample.kind = "Rounding") # if R 3.6 or later

B <- 10000
q_75 <- replicate(B, {
  y <- rnorm(100, 0, 1)
  quantile(y, 0.75)
})

mean(q_75)
sd(q_75)

#-----------------------------------------
# In practice, we can’t run a Monte Carlo simulation. Use the sample:
# set.seed(1) # if R 3.5 or earlier
set.seed(1, sample.kind = "Rounding") # if R 3.6 or later

y <- rnorm(100, 0, 1)

# Set the seed to 1 again after generating y and use 10 bootstrap samples to estimate 
# the expected value and standard error of the 75th quantile.
# set.seed(1) # if R 3.5 or earlier
set.seed(1, sample.kind = "Rounding") # if R 3.6 or later

# with 10,000 bootstrap samples
indexes <- createResample(y, 10000)
q_75_star <- sapply(indexes, function(ind){
  y_star <- y[ind]
  quantile(y_star, 0.75)
})
mean(q_75_star)
sd(q_75_star)















