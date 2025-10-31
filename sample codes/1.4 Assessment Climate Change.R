if(!require(dslabs)) install.packages("dslabs")
if(!require(tidyverse)) install.packages("tidyverse")

library(dslabs)
library(tidyverse)

data(temp_carbon)
data(greenhouse_gases)
data(historic_co2)

# Load the temp_carbon dataset from dslabs, which contains annual global temperature
# anomalies (difference from 20th century mean temperature in degrees Celsius), 
# temperature anomalies over the land and ocean, and global carbon emissions (in metric tons). 
temp_carbon %>%
  filter(!is.na(carbon_emissions)) %>%
  pull(year) %>%
  max()

temp_carbon %>%
  filter(!is.na(carbon_emissions)) %>%
  .$year %>%
  max()

temp_carbon %>%
  filter(!is.na(carbon_emissions)) %>%
  select(year) %>%
  max()

# Inspect the difference in carbon emissions in temp_carbon from the first available
# year to the last available year. 
# What is the first year for which carbon emissions (carbon_emissions) data are available?
temp_carbon %>%
  filter(!is.na(carbon_emissions)) %>%
  .$year %>%
  min()

# What is the last year for which carbon emissions data are available?
temp_carbon %>%
  filter(!is.na(carbon_emissions)) %>%
  .$year %>%
  max()

# How many times larger were carbon emissions in the last year relative to the first year?
carbon1 <- temp_carbon %>%
  filter(year == 1751) %>%
  .$carbon_emissions

carbon2 <- temp_carbon %>%
  filter(year == 2014) %>%
  .$carbon_emissions

carbon2/carbon1

# What is the first year for which global temperature anomaly (temp_anomaly) data are available?
temp_carbon %>%
  filter(!is.na(temp_anomaly)) %>%
  .$year %>%
  min()

# What is the last year for which global temperature anomaly data are available?
temp_carbon %>%
  filter(!is.na(temp_anomaly)) %>%
  .$year %>%
  max()

# How many degrees Celsius has temperature increased over the date range? 
# Compare the temperatures in the most recent year versus the oldest year.

temp1 <- temp_carbon %>%
  filter(year == "1880") %>%
  .$temp_anomaly

temp2 <- temp_carbon %>%
  filter(year == "2018") %>%
  .$temp_anomaly

temp2 - temp1

# Create a time series line plot of the temperature anomaly. 
# Only include years where temperatures are reported.

p <- temp_carbon %>%
  filter(!is.na(temp_anomaly)) %>%
  ggplot(aes(year, temp_anomaly)) +
  geom_line()

p <- p + geom_hline(aes(yintercept = 0), col = "blue")
p

# Change the y-axis label to be “Temperature anomaly (degrees C)”. Add a title, 
# “Temperature anomaly relative to 20th century mean, 1880-2018”. Also add a text
# layer to the plot: the x-coordinate should be 2000, the y-coordinate should be 0.05,
# the text should be “20th century mean”, and the text color should be blue.

p <- temp_carbon %>%
  filter(!is.na(temp_anomaly)) %>%
  ggplot(aes(year, temp_anomaly)) +
  geom_line() + 
  geom_hline(aes(yintercept=0), col='blue') +
  ylab("Temperature anomaly (degrees C)") +
  ggtitle("Temperature anomaly relative to 20th century mean, 1880-2018") +
  geom_text(aes(x = 2000, y = 0.05, label="20th century mean"), col='blue')
p

# Add layers to the previous plot to include line graphs of the temperature anomaly
# in the ocean (ocean_anomaly) and on land (land_anomaly).
temp_carbon %>%
  filter(!is.na(temp_anomaly)) %>%
  ggplot(aes(year, temp_anomaly)) +
  geom_line() +
  geom_line(aes(year, land_anomaly), col = "red") +
  geom_line(aes(year, ocean_anomaly), col = "blue") +
  ylab("Temperature anomaly (degrees C)") +
  xlim(c(1880, 2018)) +
  ggtitle("Temperature anomaly on land and ocean")

# make a line plot of concentration on the y-axis by year on the x-axis. Facet by 
#gas, aligning the plots vertically so as to ease comparisons along the year axis. 
# Add a vertical line with an x-intercept at the year 1850, noting the unofficial 
# start of the industrial revolution and widespread fossil fuel consumption.
greenhouse_gases %>%
  ggplot(aes(year, concentration)) +
  geom_line() +
  facet_grid(gas ~ ., scales = "free") +
  geom_vline(xintercept = 1850, col='red') +
  ylab("Concentration (ch4/n2o ppb, co2 ppm)") +
  ggtitle("Atmospheric greenhouse gas concentration by year, 0-2000")

# Make a time series line plot of carbon emissions (carbon_emissions) from the 
# temp_carbon dataset. The y-axis is metric tons of carbon emitted per year.
temp_carbon %>%
  filter(!is.na(carbon_emissions)) %>%
  ggplot(aes(year, carbon_emissions)) +
  geom_line() +
  ylab("Carbon emissions (metric tons)") +
  ggtitle("Annual global carbon emissions, 1751-2014")

# Make a line plot of co2 concentration over time (year), coloring by the measurement source.
co2_time <- historic_co2 %>%
  filter(!is.na(co2)) %>%
  ggplot(aes(year, co2, col=source)) +
  geom_line() +
  ggtitle("Atmospheric CO2 concentration, -800,000 BC to today") +
  ylab("co2 (ppmv)")
co2_time

# Use the co2_time plot saved above. Change the limits as directed to investigate 
# the rate of change in co2 over various periods with spikes in co2 concentration.
# Change the x-axis limits to -800,000 and -775,000. About how many years did it 
# take for co2 to rise from 200 ppmv to its peak near 275 ppmv?

co2_time <- historic_co2 %>%
  ggplot(aes(year, co2, col = source)) +
  geom_line() +
  ggtitle("Atmospheric CO2 concentration, -800,000 BC to today") +
  ylab("co2 (ppmv)")
co2_time + xlim(-800000, -775000)
