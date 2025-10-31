if(!require(tidyverse)) install.packages("tidyverse")

library(tidyverse)
options(digits = 3)    # report 3 significant digits

# A casino offers a House Special bet on roulette, which is a bet on five pockets 
# (00, 0, 1, 2, 3) out of 38 total pockets. The bet pays out 6 to 1. In other words, 
# a losing bet yields -$1 and a successful bet yields $6. A gambler wants to know the 
# chance of losing money if he places 500 bets on the roulette House Special.
# What is the expected value of the payout for one bet?

p <- 5/38
a <- 6
b <- -1
mu <- a*p + b*(1-p)
mu

# What is the standard error of the payout for one bet?
sigma <- abs(b-a) * sqrt(p*(1-p))
sigma

# What is the expected value of the average payout over 500 bets?
mu

# What is the standard error of the average payout over 500 bets?
n <- 500
sigma/sqrt(n)

# What is the expected value of the sum of 500 bets?
n*mu

# What is the standard error of the sum of 500 bets?
sqrt(n) * sigma

# Use pnorm with the expected value of the sum and standard error of the sum to calculate
# the probability of losing money over 500 bets,  
# Pr(X ≤ 0).
pnorm(0, n*mu, sqrt(n)*sigma)