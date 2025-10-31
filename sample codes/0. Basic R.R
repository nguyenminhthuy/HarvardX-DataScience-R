library(dslabs)  

# loading the the murders dataset
data(murders)

#========= DATA TYPE =========
# determining that the murders dataset is of the "data frame" class
class(murders)

# finding out more about the structure of the object
str(murders)

# showing the first 6 lines of the dataset
head(murders)

# using the accessor operator to obtain the population column
# We extract the population like this:
p <- murders$population

# This is how we do the same with the square brackets:
o <- murders[["population"]]

# We can confirm these two are the same
identical(o, p)

# displaying the variable names in the murders dataset
names(murders)

# determining how many entries are in a vector
pop <- murders$population
length(pop)

# vectors can be of class numeric and character
class(pop)

class(murders$state)

# logical vectors are either TRUE or FALSE
z <- 3 == 2
z

# obtaining the levels of a factor
levels(murders$region)

# Determine the number of regions included in this variable 
length(levels(murders$region))
nlevels(murders$region)

# The function table takes a vector as input and returns the frequency of each unique element in the vector.
x <- c("a", "a", "b", "b", "b", "c")
table(x)

# compute log base 4 of 1024
log(1024, base = 4)

#========= VECTOR =========
# We may create vectors of class numeric or character with the concatenate function
codes <- c(380, 124, 818)
country <- c("italy", "canada", "egypt")

# We can also name the elements of a numeric vector
# Note that the two lines of code below have the same result
codes <- c(italy = 380, canada = 124, egypt = 818)
codes <- c("italy" = 380, "canada" = 124, "egypt" = 818)

# We can also name the elements of a numeric vector using the names() function
codes <- c(380, 124, 818)
country <- c("italy","canada","egypt")
names(codes) <- country

# Using square brackets is useful for subsetting to access specific elements of a vector
codes[2]
codes[c(1,3)]
codes[1:2]
codes["canada"]
codes[c("egypt","italy")]

# Associate the cost values with its corresponding food item
cost <- c(50, 75, 90, 100, 150)
food <- c("pizza", "burgers", "salads", "cheese", "pasta")
names(cost) <- food

# Assign city names to `city` 
city <- c("Beijing", "Lagos", "Paris", "Rio de Janeiro", "San Juan", "Toronto")

# Store temperature values in `temp`
temp <- c(35, 88, 42, 84, 81, 30)

# Convert temperature into Celsius and overwrite the original values of 'temp' with these Celsius values
temp <- 5/9 * (temp -32)

# Create a data frame `city_temps` 
city_temps <- data.frame(name = city, temperature = temp)

# Create a vector x of integers that starts at 12 and ends at 73.
x <- 12:73

# Determine the length of object x.
length(x)

# Create a vector with the multiples of 7, smaller than 50.
seq(7, 49, 7) 
seq(0, 100, length.out = 5)

#========= SORTING =========
# Access the `state` variable and store it in an object 
states <- murders$state 

# Sort the object alphabetically and redefine the object 
states_increase <- sort(states) 
states_increase

states_decrease <- sort(states, decreasing=TRUE) 
states_decrease

# Find the index of the smallest/largest value for variable total 
which.min(murders$total)
which.max(murders$total)

#========= INDEXING FUNCTIONS =========
# Store the murder rate per 100,000 for each state, in `murder_rate`
murder_rate <- murders$total/murders$population*100000

# Store the `murder_rate < 1` in `low` 
low <- murder_rate < 1

# Create a vector ind for states in the Northeast and with murder rates lower than 1. 
northeast <- murders$region == "Northeast"
ind <- low & northeast

# Names of states in `ind` 
murders$state[ind]

# Compute the average murder rate using `mean` and store it in object named `avg`
avg <- mean(murder_rate)
avg

# How many states have murder rates below avg ? Check using sum 
ind_avg <- murder_rate < avg
sum(ind_avg)

# Store the 5 abbreviations in `abbs`. (remember that they are character vectors)
abbs <- c("MA", "ME", "MI", "MO", "MU")

# Use the %in% command to check if the entries of abbs are abbreviations in the the murders data frame
abbs %in% murders$abb

# Use the `which` command and `!` operator to find out which index abbreviations are not actually part of the dataset and store in `ind`
ind_abbs <- which(!abbs %in% murders$abb)

# Names of abbreviations in `ind`
abbs[ind_abbs]

#========= DATA WRANGLING =========
# installing and loading the dplyr package
if(!require(dplyr)) install.packages("dplyr")

library(dplyr)
murders <- mutate(murders, rate = total / population * 100000)

# subsetting with filter
filter(murders, rate <= 0.71)

# selecting columns with select
new_table <- select(murders, state, region, rate)

# using the pipe
murders %>% select(state, region, rate) %>% filter(rate <= 0.71)

# creating a data frame with stringAsFactors = FALSE
grades <- data.frame(names = c("John", "Juan", "Jean", "Yao"), 
                     exam_1 = c(95, 80, 90, 85), 
                     exam_2 = c(90, 85, 85, 90),
                     stringsAsFactors = FALSE)

#========= BASIC PLOTS =========
# a simple scatter plot of total murders versus population
pop_in_millions <- murders$population/10^6
total_gun_murders <- murders$total
plot(pop_in_millions, total_gun_murders)

# Transform population using the log10 transformation and save to object log10_population
log10_pop <- log10(murders$population)

# Transform total gun murders using log10 transformation and save to object log10_total_gun_murders
log10_total_gun_murders <- log10(total_gun_murders)

# Create a scatter plot with the log scale transformed population and murders 
plot(log10_pop, log10_total_gun_murders)

# Store the population in millions and save to population_in_millions 
pop_in_millions <- murders$population/10^6

# Create a histogram of this variable
hist(pop_in_millions)

# boxplots of murder rates by region
boxplot(population~region, data = murders)

#========= CONDITIONALS =========
# an example that tells us which states, if any, have a murder rate less than 0.5
murder_rate <- murders$total / murders$population*100000
ind <- which.min(murder_rate)
if(murder_rate[ind] < 0.5){
  print(murders$state[ind]) 
} else{
  print("No state has murder rate that low")
}

# the ifelse() function works similarly to an if-else conditional
a <- 0
ifelse(a > 0, 1/a, NA)

# the any() and all() functions evaluate logical vectors
z <- c(TRUE, TRUE, FALSE)
any(z)
all(z)

# example of defining a function to compute the average of a vector x
avg <- function(x){
  s <- sum(x)
  n <- length(x)
  s/n
}

# we see that the above function and the pre-built R mean() function are identical
x <- 1:100
identical(mean(x), avg(x))

# creating a function that computes the sum of integers 1 through n
compute_s_n <- function(n){
  x <- 1:n
  sum(x)
}
compute_s_n(10)

# Create a vector for storing results
s_n <- vector("numeric", 25)

# write a for-loop to store the results in s_n
for(n in 1:length(s_n)){
  s_n[n] <- compute_s_n(n)
}