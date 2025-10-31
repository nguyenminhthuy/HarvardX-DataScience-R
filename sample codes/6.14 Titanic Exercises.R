if(!require(dslabs)) install.packages("dslabs")
if(!require(tidyverse)) install.packages("tidyverse")
if(!require(caret)) install.packages("caret")
if(!require(lubridate)) install.packages("lubridate")
if(!require(purrr)) install.packages("purrr")
if(!require(pdftools)) install.packages("pdftools")
if(!require(broom)) install.packages("broom")
if(!exists("mnist")) mnist <- read_mnist()
if(!require(randomForest)) install.packages("randomForest")
if(!require(Rborist)) install.packages("Rborist")
if(!require(titanic)) install.packages("titanic")

library(dslabs)
library(tidyverse)
library(caret)
library(lubridate)
library(purrr)
library(pdftools)
library(randomForest)
library(titanic)    # loads titanic_train data frame

# 3 significant digits
options(digits = 3)

# clean the data - `titanic_train` is loaded with the titanic package
titanic_clean <- titanic_train %>%
  mutate(Survived = factor(Survived),
         Embarked = factor(Embarked),
         Age = ifelse(is.na(Age), median(Age, na.rm = TRUE), Age), # NA age to median age
         FamilySize = SibSp + Parch + 1) %>%    # count family members
  dplyr::select(Survived,  Sex, Pclass, Age, Fare, SibSp, Parch, FamilySize, Embarked)

# Training and test sets
# Set the seed to 42, then use the caret package to create a 20% data partition based
# on the Survived column. Assign the 20% partition to test_set and the remaining 80% 
# partition to train_set.

#set.seed(42) # if using R 3.5 or earlier
set.seed(42, sample.kind = "Rounding") # if using R 3.6 or later

test_index <- createDataPartition(titanic_clean$Survived, times = 1, p = 0.2, list = FALSE) # create a 20% test set
test_set <- titanic_clean[test_index,]
train_set <- titanic_clean[-test_index,]

# How many observations are in the training set?
nrow(train_set)

# How many observations are in the test set?
nrow(test_set)

# What proportion of individuals in the training set survived?
mean(train_set$Survived == 1)

#-----------------------------------
# Baseline prediction by guessing the outcome

# The simplest prediction method is randomly guessing the outcome without using additional 
# predictors. These methods will help us determine whether our machine learning algorithm 
# performs better than chance. How accurate are two methods of guessing Titanic passenger survival?
  
# Set the seed to 3. For each individual in the test set, randomly guess whether that person
# survived or not by sampling from the vector c(0,1) (Note: use the default argument setting 
# of prob from the sample function).

# What is the accuracy of this guessing method?

#set.seed(3)
set.seed(3, sample.kind = "Rounding")

# guess with equal probability of survival
guess <- sample(c(0,1), nrow(test_set), replace = TRUE)
mean(guess == test_set$Survived)

#-----------------------------------
# Predicting survival by sex
# What proportion of TRAINING set females survived?
train_set %>%
  group_by(Sex) %>%
  summarize(Survived = mean(Survived == 1)) %>%
  filter(Sex == "female") %>%
  pull(Survived)

# What proportion of TRAINING set males survived?
train_set %>%
  group_by(Sex) %>%
  summarize(Survived = mean(Survived == 1)) %>%
  filter(Sex == "male") %>%
  pull(Survived)

#-----------------------------------
# What is the accuracy of this sex-based prediction method on the TEST set?
# predict Survived=1 if female, 0 if male
sex_model <- ifelse(test_set$Sex == "female", 1, 0) 

# calculate accuracy
mean(sex_model == test_set$Survived)    

#-----------------------------------
# Predicting survival by passenger class
# In the TRAINING set, which class(es) (Pclass) were passengers more likely to survive than die?
train_set %>%
  group_by(Pclass) %>%
  summarize(Survived = mean(Survived == 1))

#-----------------------------------
# Predict survival using passenger class on the test set: predict survival if the survival 
# rate for a class is over 0.5, otherwise predict death.

# What is the accuracy of this class-based prediction method on the test set?
  
# predict survival only if first class
class_model <- ifelse(test_set$Pclass == 1, 1, 0)    
mean(class_model == test_set$Survived)    # calculate accuracy

#-----------------------------------
# Predicting survival by passenger class
# Use the training set to group passengers by both sex and passenger class.

# Which sex and class combinations were more likely to survive than die?
train_set %>%
  group_by(Sex, Pclass) %>%
  summarize(Survived = mean(Survived == 1)) %>%
  filter(Survived > 0.5)

#-----------------------------------
# Predicting survival by passenger class
# Predict survival using both sex and passenger class on the test set. Predict survival
# if the survival rate for a sex/class combination is over 0.5, otherwise predict death.

# What is the accuracy of this sex- and class-based prediction method on the test set?
sex_class_model <- ifelse(test_set$Sex == "female" & test_set$Pclass != 3, 1, 0)
mean(sex_class_model == test_set$Survived)

#-----------------------------------
# Confusion matrix for the sex model, class model, and combined sex and class model
confusionMatrix(data = factor(sex_model), 
                reference = factor(test_set$Survived))

confusionMatrix(data = factor(class_model), 
                reference = factor(test_set$Survived))

confusionMatrix(data = factor(sex_class_model), 
                reference = factor(test_set$Survived))

#-----------------------------------
# F1 scores
F_meas(data = factor(sex_model), reference = test_set$Survived)

F_meas(data = factor(class_model), reference = test_set$Survived)

F_meas(data = factor(sex_class_model), reference = test_set$Survived)

#-----------------------------------
# Survival by fare - LDA and QDA
# Set the seed to 1. Train a model using linear discriminant analysis (LDA) with the 
# caret lda method using fare as the only predictor.

# What is the accuracy on the test set for the LDA model?

#set.seed(1) # if using R 3.5 or earlier
set.seed(1, sample.kind = "Rounding") # if using R 3.6 or later

train_lda <- train(Survived ~ Fare, method = "lda", data = train_set)
lda_preds <- predict(train_lda, test_set)
mean(lda_preds == test_set$Survived)

#-----------------------------------
# Logistic regression models
# Set the seed to 1. Train a logistic regression model with the caret glm method using 
# age as the only predictor.

# What is the accuracy of your model (using age as the only predictor) on the test set ?

#set.seed(1) # if using R 3.5 or earlier
set.seed(1, sample.kind = "Rounding") # if using R 3.6 or later

train_glm_age <- train(Survived ~ Age, method = "glm", data = train_set)
glm_preds_age <- predict(train_glm_age, test_set)
mean(glm_preds_age == test_set$Survived)

#-----------------------------------
# Set the seed to 1. Train a logistic regression model with the caret glm method using 
# four predictors: sex, class, fare, and age.

# What is the accuracy of your model (using these four predictors) on the test set?

#set.seed(1) # if using R 3.5 or earlier
set.seed(1, sample.kind = "Rounding") # if using R 3.6 or later

train_glm <- train(Survived ~ Sex + Pclass + Fare + Age, method = "glm", data = train_set)
glm_preds <- predict(train_glm, test_set)
mean(glm_preds == test_set$Survived)

#-----------------------------------
# Set the seed to 1. Train a logistic regression model with the caret glm method using all
# predictors. Ignore warnings about rank-deficient fit.

# What is the accuracy of your model (using all predictors) on the test set?

#set.seed(1) # if using R 3.5 or earlier
set.seed(1, sample.kind = "Rounding") # if using R 3.6 or later

train_glm_all <- train(Survived ~ ., method = "glm", data = train_set)
glm_all_preds <- predict(train_glm_all, test_set)
mean(glm_all_preds == test_set$Survived)

#-----------------------------------
# kNN model
#-----------------------------------
# Set the seed to 6. Train a kNN model on the training set using the caret train function. 
# Try tuning with k = seq(3, 51, 2).

# What is the optimal value of the number of neighbors k?

#set.seed(6)
set.seed(6, sample.kind = "Rounding") # if using R 3.6 or later

train_knn <- train(Survived ~ .,
                   method = "knn",
                   data = train_set,
                   tuneGrid = data.frame(k = seq(3, 51, 2)))
train_knn$bestTune

ggplot(train_knn)

# What is the accuracy of the kNN model on the test set?
knn_preds <- predict(train_knn, test_set)
mean(knn_preds == test_set$Survived)

#-----------------------------------
# Cross-validation
#-----------------------------------
# Set the seed to 8 and train a new kNN model. Instead of the default training control, 
# use 10-fold cross-validation where each partition consists of 10% of the total. 
# Try tuning with k = seq(3, 51, 2).

#set.seed(8)
set.seed(8, sample.kind = "Rounding")    # simulate R 3.5

# What is the optimal value of k using cross-validation?
train_knn_cv <- train(Survived ~ .,
                      method = "knn",
                      data = train_set,
                      tuneGrid = data.frame(k = seq(3, 51, 2)),
                      trControl = trainControl(method = "cv", number = 10, p = 0.9))
train_knn_cv$bestTune

# What is the accuracy on the test set using the cross-validated kNN model?
knn_cv_preds <- predict(train_knn_cv, test_set)
mean(knn_cv_preds == test_set$Survived)

#-----------------------------------
# Classification tree model
#-----------------------------------
# Set the seed to 10. Use caret to train a decision tree with the rpart method. Tune the 
# complexity parameter with cp = seq(0, 0.05, 0.002).

#set.seed(10)
set.seed(10, sample.kind = "Rounding")    # simulate R 3.5

# What is the optimal value of the complexity parameter (cp)?
train_rpart <- train(Survived ~ ., 
                     method = "rpart",
                     tuneGrid = data.frame(cp = seq(0, 0.05, 0.002)),
                     data = train_set)
train_rpart$bestTune

# What is the accuracy of the decision tree model on the test set?
rpart_preds <- predict(train_rpart, test_set)
mean(rpart_preds == test_set$Survived)

# Inspect the final model and plot the decision tree.
train_rpart$finalModel # inspect final model

# # make plot of decision tree
plot(train_rpart$finalModel, margin = 0.1)
text(train_rpart$finalModel)

#-----------------------------------
# Random forest model
#-----------------------------------
# Set the seed to 14. Use the caret train() function with the rf method to train a random 
# forest. Test values of mtry = seq(1:7). Set ntree to 100.

#set.seed(14)
set.seed(14, sample.kind = "Rounding")    # simulate R 3.5

# What mtry value maximizes accuracy?
train_rf <- train(Survived ~ .,
                  data = train_set,
                  method = "rf",
                  ntree = 100,
                  tuneGrid = data.frame(mtry = seq(1:7)))
train_rf$bestTune

# What is the accuracy of the random forest model on the test set?
rf_preds <- predict(train_rf, test_set)
mean(rf_preds == test_set$Survived)

# Use varImp() on the random forest model object to determine the importance of various 
# predictors to the random forest model.

# What is the most important variable?
varImp(train_rf)    # first row







