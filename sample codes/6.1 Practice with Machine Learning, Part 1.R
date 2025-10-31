if(!require(dslabs)) install.packages("dslabs")
if(!require(tidyverse)) install.packages("tidyverse")
if(!require(caret)) install.packages("caret")
if(!require(lubridate)) install.packages("lubridate")

library(dslabs)
library(tidyverse)
library(caret)
library(lubridate)

data(reported_heights)

dat <- mutate(reported_heights, date_time = ymd_hms(time_stamp)) %>%
  filter(date_time >= make_date(2016, 01, 25) & date_time < make_date(2016, 02, 1)) %>%
  mutate(type = ifelse(day(date_time) == 25 & hour(date_time) == 8 & between(minute(date_time), 15, 30), "inclass","online")) %>%
  select(sex, type)

y <- factor(dat$sex, c("Female", "Male"))
x <- dat$type

# What proportion of the inclass group is female? 
# What proportion of the online group is female?

dat %>% 
  group_by(type) %>% 
  summarize(prop_female = mean(sex == "Female"))

# use the type variable to predict sex. 
# Assume that for each class type the students are either all male or all female, 
# based on the most prevalent sex in each class type you calculated in Q1. 
# Report the accuracy of your prediction of sex based on type. 
y_hat <- ifelse(x == "online", "Male", "Female") %>% 
  factor(levels = levels(y))
mean(y_hat==y)

# Write a line of code using the table() function to show the confusion matrix between y_hat and y
table(y_hat, y)

# What is the sensitivity of this prediction? You can use the sensitivity() function from the caret package. 
sensitivity(y_hat, y)

# What is the specificity of this prediction? You can use the specificity() function from the caret package.
pecificity(y_hat, y)

# What is the prevalence (% of females) in the dat dataset defined above?
mean(y == "Female")






























