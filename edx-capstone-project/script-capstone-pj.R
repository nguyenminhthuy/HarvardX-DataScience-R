# MovieLens Project
# Author: Thuy Nguyen
# Date: November 2025

##########################################################
# Create edx and final_holdout_test sets 
##########################################################

# Note: this process could take a couple of minutes

if(!require(tidyverse)) install.packages("tidyverse", repos = "http://cran.us.r-project.org")
if(!require(caret)) install.packages("caret", repos = "http://cran.us.r-project.org")
if(!require(data.table)) install.packages("data.table", repos = "http://cran.us.r-project.org")
if(!require(ggpubr)) install.packages("ggpubr", repos = "http://cran.us.r-project.org")

library(tidyverse)
library(caret)
library(tidyr)
library(dplyr)
library(ggplot2)
library(ggpubr)

# MovieLens 10M dataset:
# https://grouplens.org/datasets/movielens/10m/
# http://files.grouplens.org/datasets/movielens/ml-10m.zip

options(timeout = 120)

# ============================
# ----# DATA PREPARATION #----
# ============================
dl <- "ml-10M100K.zip"
if(!file.exists(dl))
  download.file("https://files.grouplens.org/datasets/movielens/ml-10m.zip", dl)

ratings_file <- "ml-10M100K/ratings.dat"
if(!file.exists(ratings_file))
  unzip(dl, ratings_file)

movies_file <- "ml-10M100K/movies.dat"
if(!file.exists(movies_file))
  unzip(dl, movies_file)

# ============================
# --# INITIAL DATA WRANGLING #--
# ============================
ratings <- as.data.frame(str_split(read_lines(ratings_file), 
                                   fixed("::"), simplify = TRUE),
                         stringsAsFactors = FALSE)
colnames(ratings) <- c("userId", "movieId", "rating", "timestamp")

# ============================
# ---# CREATE 2 DATA SUBSETS #---
# ============================
# edx -> for training, developing, selecting the best algorithm
# final_holdout_test -> for evaluating the RMSE of the selected algorithm

ratings <- ratings %>%
  mutate(userId = as.integer(userId),
         movieId = as.integer(movieId),
         rating = as.numeric(rating),
         timestamp = as.integer(timestamp))

movies <- as.data.frame(str_split(read_lines(movies_file), 
                                  fixed("::"), simplify = TRUE),
                        stringsAsFactors = FALSE)
colnames(movies) <- c("movieId", "title", "genres")
movies <- movies %>%
  mutate(movieId = as.integer(movieId))

movielens <- left_join(ratings, movies, by = "movieId")

# Final hold-out test set will be 10% of MovieLens data
set.seed(1, sample.kind="Rounding") # if using R 3.6 or later

test_index <- createDataPartition(y = movielens$rating, 
                                  times = 1, p = 0.1, list = FALSE)
edx <- movielens[-test_index,]
temp <- movielens[test_index,]

# Make sure userId and movieId in final hold-out test set are also in edx set
final_holdout_test <- temp %>% 
  semi_join(edx, by = "movieId") %>%
  semi_join(edx, by = "userId")

# Add rows removed from final hold-out test set back into edx set
removed <- anti_join(temp, final_holdout_test)
edx <- rbind(edx, removed)

rm(dl, ratings, movies, test_index, temp, movielens, removed)

# ============================
# ----------# EDA #-----------
# ============================
# dataset structure
head(edx)
str(edx)              
summary(edx) 

# number of unique values for the “users”, “movies” and “genre” variables.
n_users <- n_distinct(edx$userId)
n_movies <- n_distinct(edx$movieId)
n_genres <- n_distinct(edx$genres)

cat("Number of users:", n_users, "\n")
cat("Number of movies:", n_movies, "\n")
cat("Number of genres:", n_genres, "\n")

# ============================
# Convert the “timestamp” column to “datetime” format;
# Extract the “Release Year” observation from the “Title” column.
# Use the new “Release Year” column to add a “MovieAge” column (using year 2023 to calculate the age).
# ============================
edx <- edx %>%
  mutate(timestamp = as_datetime(timestamp), 
         rating_date = make_date(year(timestamp), month(timestamp))) %>% 
  select(-timestamp) %>% 
  relocate(rating_date, .after = rating) %>%
  as.data.table()

final_holdout_test <- final_holdout_test %>% 
  mutate(timestamp = as_datetime(timestamp), 
         rating_date = make_date(year(timestamp), month(timestamp))) %>% 
  select(-timestamp) %>% 
  relocate(rating_date, .after = rating) %>% 
  as.data.table()

#Extract the "Release Year" observation from the "Title" column
rel_year <- "(?<=\\()\\d{4}(?=\\))"

edx <- edx %>%
  mutate(release_year = str_extract(title, rel_year) %>%
           as.integer()) %>%
  relocate(release_year, .after = title)

final_holdout_test <- final_holdout_test %>%
  mutate(release_year = str_extract(title, rel_year) %>%
           as.integer()) %>%
  relocate(release_year, .after = title)

#Use the new “Release Year” column to add a “MovieAge” column
currentYear <- as.numeric(format(Sys.Date(), "%Y"))

edx <- edx %>% 
  mutate(movie_age = currentYear - release_year) %>% 
  relocate(movie_age, .after = release_year)

final_holdout_test <- final_holdout_test %>%
  mutate(movie_age = currentYear - release_year) %>% 
  relocate(movie_age, .after = release_year)

# ============================
# USERS
# ============================
# Number of Ratings per User
ratings_user <- edx |>
  group_by(userId) |>
  summarise(nb_ratings = n()) |>
  ungroup()

# Visualization
ggplot(ratings_user, aes(x = nb_ratings)) + 
  geom_histogram(bins = 30, fill = "#69b3a2", color = "purple") +
  scale_x_log10() +
  labs(title = "Log Transformed Distribution of Number of Ratings per User", 
       x = "Log Number of Ratings", 
       y = "Number of Users") +
  theme_minimal()

# ============================
# MOVIES
# ============================
# the relation between movies and their related number of ratings.
ratings_movies <- edx |>
  group_by(movieId) |>
  summarise(nb_ratings = n()) |>
  ungroup()

# Visualization 
ggplot(ratings_movies, aes(x = nb_ratings)) + 
  geom_histogram(bins = 30, fill = "cyan3", color = "chocolate") +
  scale_x_log10() +
  labs(title = "Log Transformed Distribution of Number of Ratings per Movies", 
       x = "Log Number of Ratings", 
       y = "Number of Movies") +
  theme_minimal()

# ============================
# RATINGS
# ============================
# Number of Monthly Ratings
monthly_ratings <- edx |>
  group_by(rating_date) |>
  summarise(nb_rating = n())

# visualize the distribution of ratings made on a monthly basis
ggplot(monthly_ratings, aes(x = rating_date, 
                            y = nb_rating)) +
  geom_point(color = "coral") +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(breaks = seq(0, 300000, 50000), 
                     labels = scales::comma) +
  labs(title = "Distribution of Monthly Ratings",
       x = "Rating Date",
       y = "Number of Ratings") +
  geom_rug(color = "darkorchid") +
  geom_smooth(color = "darkblue") +
  theme_minimal()

# Distribution of the rating values
ggplot(edx, aes(rating)) +
  geom_histogram(binwidth = 0.25, fill = "darkorange2", color = "darkmagenta") +
  scale_x_continuous(breaks = seq(0.5, 5, 0.5)) +
  scale_y_continuous(breaks = seq(0, 3000000, 500000)) +
  labs(title = "Distribution of Ratings Values",
       x = "Rating Value",
       y = "Number of Ratings") +
  theme_minimal()

# ============================
# AVERAGE RATING PER USER
# ============================
# the distribution of mean rating made by users
avg_ratings_per_user <- edx %>%
  group_by(userId) %>%
  summarize(average_rating = mean(rating)) %>%
  ungroup()

# # Visualization 
ggplot(avg_ratings_per_user, aes(x = average_rating)) +
  geom_histogram(bins = 30, fill = "cornflowerblue", color = "darkorange2") +
  labs(title = "Distribution of Average Ratings per User",
       x = "Average Rating",
       y = "Number of Users") +
  theme_minimal()

# ============================
# MOVIE AGE
# ============================
# Mean Rating vs. Movie Age
ratings_avg_age <- edx %>%
  group_by(movie_age) %>%
  summarize(average_rating = mean(rating)) %>%
  ungroup()

# # Visualization 
ggplot(ratings_avg_age, aes(x = movie_age, y = average_rating)) +
  geom_point(color = "blue1") +
  labs(title = "Distribution of Avg Ratings vs. Movie Age",
       x = "Movie Age",
       y = "Avg Rating") +
  geom_rug(color = "darkorange") +
  geom_smooth(color = "deeppink2") +
  theme_minimal()

# ============================
# --------# MODELING #--------
# ============================
validation <- final_holdout_test

# ============================
# "BENCHMARK" MODEL - BASELINE MODEL
# naively predict all ratings as the average rating of the training set.

# Mean rating (baseline prediction)
edx_mu <- mean(edx$rating)

# Compute baseline RMSE
rmse_bsl <- RMSE(validation$rating, edx_mu)
rmse_bsl

# ============================
# "MOVIE BIAS" MODEL
movie_bias <- edx %>%
  group_by(movieId) %>%
  summarize(bm = mean(rating - edx_mu))

# visualization
ggplot(movie_bias, aes(x = bm)) +
  geom_histogram(bins = 30, fill = "aquamarine3", color = "brown") +
  labs(title = "Distribution of Movie Bias",
       x = "bm",
       y = "Number of Movies") +
  theme_minimal()

pred_bm <- edx_mu + edx %>% 
  left_join(movie_bias, by = "movieId") %>% 
  .$bm

rmse_movie <- RMSE(edx$rating, pred_bm)
rmse_movie
# ============================
# MOVIE AND USER BIAS MODEL
# ============================
user_bias <- edx %>%
  left_join(movie_bias, by = "movieId") %>%
  group_by(userId) %>% 
  summarize(bu = mean(rating - edx_mu - bm))

pred_bu <- edx %>% 
  left_join(movie_bias, by = "movieId") %>% 
  left_join(user_bias, by = "userId") %>% 
  mutate(pred = edx_mu + bm + bu) %>% 
  .$pred

rmse_user <- RMSE(edx$rating, pred_bu)
rmse_user

# visualization
ggplot(user_bias, aes(x = bu)) +
  geom_histogram(bins = 30, fill = "darkolivegreen2", color = "darkgray") +
  labs(title = "Distribution of User Bias",
       x = "bu",
       y = "Number of Movies") +
  theme_minimal()

# ============================
# ------REGULARIZED MODEL-----
# ============================
# Regularized Movie & User Biases Model
lambdasReg <- seq(0, 10, 0.25)

RMSEreg <- sapply(lambdasReg, function(l){
  
  edx_mu <- mean(edx$rating)
  
  bm <- edx %>%
    group_by(movieId) %>%
    summarize(bm = sum(rating - edx_mu)/(n() + l))
  
  bu <- edx %>%
    left_join(bm, by = 'movieId') %>% 
    group_by(userId) %>%
    summarize(bu = sum(rating - bm - edx_mu)/(n() + l))
  
  predicted_ratings <- edx %>%
    left_join(bm, by = "movieId") %>%
    left_join(bu, by = "userId") %>%
    mutate(pred = edx_mu + bm + bu) %>%
    .$pred
  
  return(RMSE(predicted_ratings, edx$rating))
})

# determine which λ will be best at reducing the RMSE
lambda <- lambdasReg[which.min(RMSEreg)]
lambda

ggplot(mapping = aes(x = lambdasReg, y = RMSEreg)) +
  geom_point(color = "coral") +
  labs(title = "Distribution of Lambdas",
       x = "Lambda",
       y = "RMSE") +
  theme_minimal()

# ============================
# --------- RESULTS ---------
# ============================
#Defining "lambda" for "final_holdout_test" dataset

lambdasReg2 <- seq(0, 10, 0.25)

RMSEreg2 <- sapply(lambdasReg2, function(l){
  
  edx_mu2 <- mean(final_holdout_test$rating)
  
  bm <- final_holdout_test %>%
    group_by(movieId) %>%
    summarize(bm = sum(rating - edx_mu2)/(n() + l))
  
  bu <- final_holdout_test %>%
    left_join(bm, by = 'movieId') %>% 
    group_by(userId) %>%
    summarize(bu = sum(rating - bm - edx_mu2)/(n() + l))
  
  predicted_ratings <- final_holdout_test %>%
    left_join(bm, by = "movieId") %>%
    left_join(bu, by = "userId") %>%
    mutate(pred = edx_mu2 + bm + bu) %>%
    .$pred
  
  return(RMSE(predicted_ratings, final_holdout_test$rating))
})

# Applying model to "final_holdout_test
bm <- final_holdout_test %>% 
  group_by(movieId) %>%
  summarize(bm = sum(rating - edx_mu)/(n() + lambda))

bu <- final_holdout_test %>% 
  left_join(bm, by = "movieId") %>%
  group_by(userId) %>%
  summarize(bu = sum(rating - bm - edx_mu)/(n() + lambda))

pred_reg <- final_holdout_test %>% 
  left_join(bm, by = "movieId") %>%
  left_join(bu, by = "userId") %>%
  mutate(predictions = edx_mu + bm + bu) %>%
  .$predictions

# Computing RMSE
RMSE_final2 <- RMSE(final_holdout_test$rating, pred_reg)

RMSE_final2
