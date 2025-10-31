if(!require(dslabs)) install.packages("dslabs")
if(!require(tidyverse)) install.packages("tidyverse")

library(dslabs)
library(tidyverse)

# ----- STARS EXERCISE ------
data(stars)
options(digits = 3)   # report 3 significant digits

mean(stars$magnitude)
sd(stars$magnitude)

# Make a density plot of the magnitude.
stars %>%
  ggplot(aes(magnitude)) +
  geom_density()

# the distribution of star temperature.
stars %>%
  ggplot(aes(temp)) +
  geom_density()

# Make a scatter plot of the data with temperature on the x-axis and magnitude on the y-axis
stars %>%
  ggplot(aes(temp, magnitude)) +
  geom_point()

# For various reasons, scientists do not always follow straight conventions when 
# making plots, and astronomers usually transform values of star luminosity and 
# temperature before plotting. Flip the y-axis so that lower values of magnitude 
# are at the top of the axis (recall that more luminous stars have lower magnitude) 
# using scale_y_reverse. Take the log base 10 of temperature and then also flip the x-axis.

stars %>%
  ggplot(aes(x=log10(temp), magnitude)) +
  scale_x_reverse() +
  scale_y_reverse() +
  geom_point()

stars %>%
  ggplot(aes(log10(temp), magnitude)) +
  geom_point() +
  geom_text(aes(label = star)) +
  scale_x_reverse() +
  scale_y_reverse()

# Remove the text labels and color the points by star type. 
# This classification describes the properties of the star’s spectrum, the amount
# of light produced at various wavelengths.

stars %>%
  ggplot(aes(log10(temp), magnitude, col = type)) +
  geom_point() +
  scale_x_reverse() +
  scale_y_reverse()