if(!require(dslabs)) install.packages("dslabs")
if(!require(tidyverse)) install.packages("tidyverse")
if(!require(HistData)) install.packages("HistData")

library(dslabs)
library(tidyverse)
library(HistData)
library(Lahman)

# ----- Correlation ------
# Case Study: is height hereditary?

#Key points

# Galton tried to predict sons’ heights based on fathers’ heights.
# The mean and standard errors are insufficient for describing an important characteristic
# of the data: the trend that the taller the father, the taller the son.
# The correlation coefficient is an informative summary of how two variables move together 
# that can be used to predict one variable using the other.

data("GaltonFamilies")
set.seed(1989, sample.kind="Rounding") #if you are using R 3.6 or later

female_heights <- GaltonFamilies %>%     
  filter(gender == "female") %>%     
  group_by(family) %>%     
  sample_n(1) %>%     
  ungroup() %>%     
  select(mother, childHeight) %>%     
  rename(daughter = childHeight)

# Fit a linear regression model predicting the mothers’ heights using daughters’ heights.
# What is the slope of the model?
fit <- lm(mother ~ daughter, data = female_heights)
fit$coef[2]

# What the intercept of the model?
fit$coef[1]

# Predict mothers’ heights using the model.
# What is the predicted height of the first mother in the dataset?
predict(fit)[1]

# What is the actual height of the first mother in the dataset?
female_heights$mother[1]

# Before we get started, we want to generate two tables: one for 2002 and another for the 
# average of 1999-2001 seasons. We want to define per plate appearance statistics, keeping 
# only players with more than 100 plate appearances. Here is how we create the 2002 table:
bat_02 <- Batting %>% filter(yearID == 2002) %>%
  mutate(pa = AB + BB, singles = (H - X2B - X3B - HR)/pa, bb = BB/pa) %>%
  filter(pa >= 100) %>%
  select(playerID, singles, bb)

# How many players had a single rate mean_singles of greater than 0.2 per plate appearance over 1999-2001?
bat_99_01 <- Batting %>% 
  filter(yearID %in% 1999:2001) %>%
  mutate(pa = AB + BB, singles = (H - X2B - X3B - HR)/pa, bb = BB/pa) %>%
  filter(pa >= 100) %>%
  group_by(playerID) %>%
  summarize(mean_singles = mean(singles), mean_bb = mean(bb))

sum(bat_99_01$mean_singles > 0.2)

# How many players had a BB rate mean_bb of greater than 0.2 per plate appearance over 1999-2001?
sum(bat_99_01$mean_bb > 0.2)

# What is the correlation between 2002 singles rates and 1999-2001 average singles rates?
dat <- inner_join(bat_02, bat_99_01)
cor(dat$singles, dat$mean_singles)

# What is the correlation between 2002 BB rates and 1999-2001 average BB rates?
cor(dat$bb, dat$mean_bb)

# Make scatterplots of mean_singles versus singles and mean_bb versus bb.
# Are either of these distributions bivariate normal?
dat %>%
  ggplot(aes(singles, mean_singles)) +
  geom_point()

dat %>%
  ggplot(aes(bb, mean_bb)) +
  geom_point()

# What is the coefficient of mean_singles, the slope of the fit?
fit_singles <- lm(singles ~ mean_singles, data = dat)
fit_singles$coef[2]

# What is the coefficient of mean_bb, the slope of the fit?
fit_bb <- lm(bb ~ mean_bb, data = dat)
fit_bb$coef[2]





