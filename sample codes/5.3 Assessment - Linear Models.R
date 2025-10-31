if(!require(dslabs)) install.packages("dslabs")
if(!require(tidyverse)) install.packages("tidyverse")

library(dslabs)
library(tidyverse)
library(Lahman)

Teams_small <- Teams %>% 
  filter(yearID %in% 1961:2001) %>% 
  mutate(avg_attendance = attendance/G)

# For every 1 run scored per game, average attendance increases by how much?
# find regression line predicting attendance from R and take slope
Teams_small %>% 
  mutate(R_per_game = R/G) %>% 
  lm(avg_attendance ~ R_per_game, data = .) %>% 
  .$coef %>%
  .[2]

Teams_small %>% 
  mutate(HR_per_game = HR/G) %>% 
  lm(avg_attendance ~ HR_per_game, data = .) %>% 
  .$coef %>%
  .[2]

# For every game won in a season, how much does average attendance increase?
Teams_small %>% 
  lm(avg_attendance ~ W, data = .) %>%
  .$coef %>%
  .[2]

# Suppose a team won zero games in a season.
# Predict the average attendance.
Teams_small %>% 
  lm(avg_attendance ~ W, data = .) %>% 
  .$coef %>%
  .[1]

# Use year to predict average attendance.
# How much does average attendance increase each year?
Teams_small %>% 
  lm(avg_attendance ~ yearID, data = .) %>% 
  .$coef %>%
  .[2]

# Are wins and runs per game or wins and home runs per game correlated?
# What is the correlation coefficient for wins and runs per game?
cor(Teams_small$W, Teams_small$R/Teams_small$G)

# What is the correlation coefficient for wins and home runs per game?
cor(Teams_small$W, Teams_small$HR/Teams_small$G)

# How many observations are in the 8 win strata? (Note that due to division and rounding, 
# these teams have 75-85 wins.)
dat <- Teams_small %>%
  mutate(W_strata = round(W/10)) %>%
  filter(W_strata >= 5 & W_strata <= 10)

sum(dat$W_strata == 8)

# Calculate the slope of the regression line predicting average attendance given RUNS per
# game for each of the win strata.
# Which win stratum has the largest regression line slope?

# calculate slope of regression line after stratifying by R per game
dat %>%  
  group_by(W_strata) %>%
  summarize(slope = cor(R/G, avg_attendance)*sd(avg_attendance)/sd(R/G))

# Calculate the slope of the regression line predicting average attendance given HR per
# game for each of the win strata.
# Which win stratum has the largest regression line slope?

# calculate slope of regression line after stratifying by HR per game
dat %>%  
  group_by(W_strata) %>%
  summarize(slope = cor(HR/G, avg_attendance)*sd(avg_attendance)/sd(HR/G))

# What is the estimate of the effect of runs per game on average attendance?
fit <- Teams_small %>% 
  mutate(R_per_game = R/G,
         HR_per_game = HR/G) %>%
  lm(avg_attendance ~ R_per_game + HR_per_game + W + yearID, data = .)

tidy(fit) %>%
  filter(term == "R_per_game") %>%
  pull(estimate)

# What is the estimate of the effect of home runs per game on average attendance?
tidy(fit) %>%
  filter(term == "HR_per_game") %>%
  pull(estimate)

# What is the estimate of the effect of number of wins in a season on average attendance?
tidy(fit) %>%
  filter(term == "W") %>%
  pull(estimate)

# Suppose a team averaged 5 runs per game, 1.2 home runs per game, and won 80 games in a season.
#What would this team’s average attendance be in 2002?
predict(fit, data.frame(R_per_game = 5, HR_per_game = 1.2, W = 80, yearID = 2002))

# What would this team’s average attendance be in 1960?
predict(fit, data.frame(R_per_game = 5, HR_per_game = 1.2, W = 80, yearID = 1960))

# What is the correlation between the predicted attendance and actual attendance?
newdata <- Teams %>%
  filter(yearID == 2002) %>%
  mutate(avg_attendance = attendance/G,
         R_per_game = R/G,
         HR_per_game = HR/G)

preds <- predict(fit, newdata)
cor(preds, newdata$avg_attendance)




