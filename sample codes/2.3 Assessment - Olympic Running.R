if(!require(tidyverse)) install.packages("tidyverse")

library(tidyverse)
options(digits = 3)    # report 3 significant digits


# In the 200m dash finals in the Olympics, 8 runners compete for 3 medals (order matters). 
# In the 2012 Olympics, 3 of the 8 runners were from Jamaica and the other 5 were from 
# different countries. The three medals were all won by Jamaica (Usain Bolt, Yohan Blake,
# and Warren Weir).

# How many different ways can the 3 medals be distributed across 8 runners?
medals <- permutations(8,3)
nrow(medals)

# How many different ways can the three medals be distributed among the 3 runners from Jamaica?
jamaica <- permutations(3,3)
nrow(jamaica)

# What is the probability that all 3 medals are won by Jamaica?
nrow(jamaica)/nrow(medals)

# Run a Monte Carlo simulation on this vector representing the countries of the 
# 8 runners in this race:
runners <- c("Jamaica", "Jamaica", "Jamaica", "USA", "Ecuador", 
             "Netherlands", "France", "South Africa")

#For each iteration of the Monte Carlo simulation, within a replicate loop, select 
# 3 runners representing the 3 medalists and check whether they are all from Jamaica. 
# Repeat this simulation 10,000 times. Set the seed to 1 before running the loop.
#Calculate the probability that all the runners are from Jamaica.
set.seed(1)
runners <- c("Jamaica", "Jamaica", "Jamaica", "USA", "Ecuador", 
             "Netherlands", "France", "South Africa")
B <- 10000
all_jamaica <- replicate(B, {
  results <- sample(runners, 3)
  all(results == "Jamaica")
})
mean(all_jamaica)


