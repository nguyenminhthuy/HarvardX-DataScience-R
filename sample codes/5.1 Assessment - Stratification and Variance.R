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

female_heights <- GaltonFamilies%>%     
  filter(gender == "female") %>%     
  group_by(family) %>%     
  sample_n(1) %>%     
  ungroup() %>%     
  select(mother, childHeight) %>%     
  rename(daughter = childHeight)

# Mean of mothers’ heights
mean(female_heights$mother)

# Standard deviation of mothers’ heights
sd(female_heights$mother)

# Mean of daughters’ heights
mean(female_heights$daughter)

# Standard deviation of daughters’ heights
sd(female_heights$daughter)

# Correlation coefficient
cor(female_heights$mother, female_heights$daughter)

# Calculate the slope and intercept of the regression line predicting daughters’ heights
# given mothers’ heights. Given an increase in mother’s height by 1 inch, how many inches
# is the daughter’s height expected to change?

# Slope of regression line predicting daughters’ height from mothers’ heights
r <- cor(female_heights$mother, female_heights$daughter)
s_y <- sd(female_heights$daughter)
s_x <- sd(female_heights$mother)
r * s_y/s_x

# Intercept of regression line predicting daughters’ height from mothers’ heights
mu_y <- mean(female_heights$daughter)
mu_x <- mean(female_heights$mother)
mu_y - (r * s_y/s_x)*mu_x

# Change in daughter’s height in inches given a 1 inch increase in the mother’s height
r * s_y/s_x

# What percent of the variability in daughter heights is explained by the mother’s height?
r^2*100

# A mother has a height of 60 inches.
# What is the conditional expected value of her daughter’s height given the mother’s height?
m = r * s_y/s_x
b = mu_y - (r * s_y/s_x)*mu_x
x = 60
m*x+b










