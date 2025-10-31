if(!require(tidyverse)) install.packages("tidyverse")

library(tidyverse)
options(digits = 3)    # report 3 significant digits


# A restaurant manager wants to advertise that his lunch special offers enough choices 
# to eat different meals every day of the year. He doesn’t think his current special 
# actually allows that number of choices, but wants to change his special if needed to
# allow at least 365 choices.
# A meal at the restaurant includes 1 entree, 2 sides, and 1 drink. He currently offers 
# a choice of 1 entree from a list of 6 options, a choice of 2 different sides from a 
# list of 6 options, and a choice of 1 drink from a list of 2 options.

# How many meal combinations are possible with the current menu?
6 * nrow(combinations(6,2)) * 2

# The manager has one additional drink he could add to the special.
# How many combinations are possible if he expands his original special to 3 drink options?
6 * nrow(combinations(6,2)) * 3

# The manager decides to add the third drink but needs to expand the number of options. 
# The manager would prefer not to change his menu further and wants to know if he can 
# meet his goal by letting customers choose more sides.
# How many meal combinations are there if customers can choose from 6 entrees, 3 drinks,
# and select 3 sides from the current 6 options?
6 * nrow(combinations(6,3)) * 3

# The manager is concerned that customers may not want 3 sides with their meal. He is
# willing to increase the number of entree choices instead, but if he adds too many 
# expensive options it could eat into profits. He wants to know how many entree choices
# he would have to offer in order to meet his goal.
# What is the minimum number of entree options required in order to generate more than 
# 365 combinations?
entree_choices <- function(x){
  x * nrow(combinations(6,2)) * 3
}

combos <- sapply(1:12, entree_choices)

data.frame(entrees = 1:12, combos = combos) %>%
  filter(combos > 365) %>%
  min(.$entrees)

# The manager isn’t sure he can afford to put that many entree choices on the lunch
# menu and thinks it would be cheaper for him to expand the number of sides. He wants 
# to know how many sides he would have to offer to meet his goal of at least 365 combinations.
# What is the minimum number of side options required in order to generate more than 365 combinations?


side_choices <- function(x){
  6 * nrow(combinations(x, 2)) * 3
}

combos <- sapply(2:12, side_choices)

data.frame(sides = 2:12, combos = combos) %>%
  filter(combos > 365) %>%
  min(.$sides)

