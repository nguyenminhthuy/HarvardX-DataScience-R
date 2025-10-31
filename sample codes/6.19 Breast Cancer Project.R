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
if(!require(rafalib)) install.packages("rafalib")

library(dslabs)
library(tidyverse)
library(caret)
library(lubridate)
library(purrr)
library(pdftools)
library(randomForest)

options(digits = 3)
data(brca)

#----------------------------------
# Dimensions and properties
#----------------------------------
# How many samples are in the dataset?
# How many predictors are in the matrix?
# What proportion of the samples are malignant?
# Which column number has the highest mean?
# Which column number has the lowest standard deviation?

dim(brca$x)[1]
dim(brca$x)[2]
mean(brca$y == "M")
which.max(colMeans(brca$x))
which.min(colSds(brca$x))

#----------------------------------
# Scaling the matrix
#----------------------------------
# Use sweep() two times to scale each column: subtract the column means of brca$x, 
# then divide by the column standard deviations of brca$x.

x_centered <- sweep(brca$x, 2, colMeans(brca$x))
x_scaled <- sweep(x_centered, 2, colSds(brca$x), FUN = "/")

# after scaling, what is the standard deviation of the first column?
sd(x_scaled[,1])

# After scaling, what is the median value of the first column?
median(x_scaled[,1])

#----------------------------------
# Scaling the matrix
#----------------------------------
# What is the average distance between the first sample, which is benign, and other benign samples?

d_samples <- dist(x_scaled)
dist_BtoB <- as.matrix(d_samples)[1, brca$y == "B"]
mean(dist_BtoB[2:length(dist_BtoB)])

# What is the average distance between the first sample and malignant samples?
dist_BtoM <- as.matrix(d_samples)[1, brca$y == "M"]
mean(dist_BtoM)

#----------------------------------
# Heatmap of features
#----------------------------------
# Make a heatmap of the relationship between features using the scaled matrix.
d_features <- dist(t(x_scaled))
heatmap(as.matrix(d_features), labRow = NA, labCol = NA)

#----------------------------------
# Hierarchical clustering
#----------------------------------
# Perform hierarchical clustering on the 30 features. Cut the tree into 5 groups.
# All but one of the answer options are in the same group.

# Which is in a different group?
h <- hclust(d_features)
groups <- cutree(h, k = 5)
split(names(groups), groups)

#----------------------------------
# PCA: proportion of variance
#----------------------------------
# Perform a principal component analysis of the scaled matrix.
# What proportion of variance is explained by the first principal component?

# How many principal components are required to explain at least 90% of the variance?
pca <- prcomp(x_scaled)
summary(pca)

#----------------------------------
# PCA: plotting PCs
#----------------------------------
# Plot the first two principal components with color representing tumor type (benign/malignant).
data.frame(pca$x[,1:2], type = brca$y) %>%
  ggplot(aes(PC1, PC2, color = type)) +
  geom_point()


# Make a boxplot of the first 10 PCs grouped by tumor type.
data.frame(type = brca$y, pca$x[,1:10]) %>%
  gather(key = "PC", value = "value", -type) %>%
  ggplot(aes(PC, value, fill = type)) +
  geom_boxplot()

# Set the seed to 1, then create a data partition splitting brca$y and the scaled version of the brca$x matrix into a 20% test set and 80% train using the following code:

# set.seed(1) if using R 3.5 or earlier
set.seed(1, sample.kind = "Rounding")    # if using R 3.6 or later

test_index <- createDataPartition(brca$y, times = 1, p = 0.2, list = FALSE)
test_x <- x_scaled[test_index,]
test_y <- brca$y[test_index]
train_x <- x_scaled[-test_index,]
train_y <- brca$y[-test_index]

#----------------------------------
# Training and test sets
#----------------------------------
# Check that the training and test sets have similar proportions of benign and malignant tumors.

# What proportion of the training set is benign?
mean(train_y == "B")

# What proportion of the test set is benign?
mean(test_y == "B")

#----------------------------------
# K-means Clustering
#----------------------------------
# The predict_kmeans() function defined here takes two arguments - a matrix of observations 
# x and a k-means object k - and assigns each row of x to a cluster from k.

predict_kmeans <- function(x, k) {
  centers <- k$centers    # extract cluster centers
  # calculate distance to cluster centers
  distances <- sapply(1:nrow(x), function(i){
    apply(centers, 1, function(y) dist(rbind(x[i,], y)))
  })
  max.col(-t(distances))  # select cluster with min distance to center
}

# Set the seed to 3. Perform k-means clustering on the training set with 2 centers and 
# assign the output to k. Then use the predict_kmeans() function to make predictions 
# on the test set.

# What is the overall accuracy?
# set.seed(3) if using R 3.5 or earlier
set.seed(3, sample.kind = "Rounding")    # if using R 3.6 or later

k <- kmeans(train_x, centers = 2)
kmeans_preds <- ifelse(predict_kmeans(test_x, k) == 1, "B", "M")
mean(kmeans_preds == test_y)

# What proportion of benign tumors are correctly identified?
sensitivity(factor(kmeans_preds), test_y, positive = "B")

# What proportion of malignant tumors are correctly identified?
sensitivity(factor(kmeans_preds), test_y, positive = "M")

#----------------------------------
# Logistic regression model
#----------------------------------
# Fit a logistic regression model on the training set with caret::train() using all 
# predictors. Ignore warnings about the algorithm not converging. Make predictions 
# on the test set.

# What is the accuracy of the logistic regression model on the test set?
train_glm <- train(train_x, train_y, method = "glm")
glm_preds <- predict(train_glm, test_x)
mean(glm_preds == test_y)

#----------------------------------
# LDA and QDA models
#----------------------------------
# Train an LDA model and a QDA model on the training set. Make predictions on the test 
# set using each model.

# What is the accuracy of the LDA model on the test set?
train_lda <- train(train_x, train_y, method = "lda")
lda_preds <- predict(train_lda, test_x)
mean(lda_preds == test_y)

# What is the accuracy of the QDA model on the test set?
train_qda <- train(train_x, train_y, method = "qda")
qda_preds <- predict(train_qda, test_x)
mean(qda_preds == test_y)

#----------------------------------
# Loess model
#----------------------------------
# Set the seed to 5, then fit a loess model on the training set with the caret package. 
# You will need to install the gam package if you have not yet done so. Use the default 
# tuning grid. This may take several minutes; ignore warnings. Generate predictions on 
# the test set.

# What is the accuracy of the loess model on the test set?
# set.seed(5)
set.seed(5, sample.kind = "Rounding") # simulate R 3.5

train_loess <- train(train_x, train_y, method = "gamLoess")

#----------------------------------
# K-nearest neighbors model
#----------------------------------
# Set the seed to 7, then train a k-nearest neighbors model on the training set using the 
# caret package. Try odd values of k from 3 to 21. Use the final model to generate 
# predictions on the test set.

# set.seed(7)
set.seed(7, sample.kind = "Rounding") # simulate R 3.5

# What is the final value of k used in the model?
tuning <- data.frame(k = seq(3, 21, 2))
train_knn <- train(train_x, train_y,
                   method = "knn", 
                   tuneGrid = tuning)
train_knn$bestTune

# What is the accuracy of the kNN model on the test set?
knn_preds <- predict(train_knn, test_x)
mean(knn_preds == test_y)

#----------------------------------
# Random forest model
#----------------------------------
# Set the seed to 9, then train a random forest model on the training set using the caret 
# package. Test mtry values of c(3, 5, 7, 9). Use the argument importance = TRUE so that 
# feature importance can be extracted. Generate predictions on the test set.
# Note: please use c(3, 5, 7, 9) instead of seq(3, 9, 2) in tuneGrid.

# set.seed(9)
set.seed(9, sample.kind = "Rounding") # simulate R 3.5

# What value of mtry gives the highest accuracy?
tuning <- data.frame(mtry = c(3, 5, 7, 9))
train_rf <- train(train_x, train_y,
                  method = "rf",
                  tuneGrid = tuning,
                  importance = TRUE)
train_rf$bestTune

# What is the accuracy of the random forest model on the test set?
rf_preds <- predict(train_rf, test_x)
mean(rf_preds == test_y)

# What is the most important variable in the random forest model? Be sure to enter the 
# variable name exactly as it appears in the dataset.
varImp(train_rf)

#----------------------------------
# Ensemble
#----------------------------------
# Create an ensemble using the predictions from the 7 models created in the previous exercises: 
# k-means, logistic regression, LDA, QDA, loess, k-nearest neighbors, and random forest. 
# Use the ensemble to generate a majority prediction of the tumor type (if most models suggest 
# the tumor is malignant, predict malignant).

# What is the accuracy of the ensemble prediction?
ensemble <- cbind(glm = glm_preds == "B", 
                  lda = lda_preds == "B", 
                  qda = qda_preds == "B", 
                  loess = loess_preds == "B", 
                  rf = rf_preds == "B", 
                  knn = knn_preds == "B", 
                  kmeans = kmeans_preds == "B")

ensemble_preds <- ifelse(rowMeans(ensemble) > 0.5, "B", "M")
mean(ensemble_preds == test_y)

# Make a table of the accuracies of the 7 models and the accuracy of the ensemble model.
# Which of these models has the highest accuracy?
models <- c("K means", "Logistic regression", "LDA", "QDA", "Loess",
            "K nearest neighbors", "Random forest", "Ensemble")
accuracy <- c(mean(kmeans_preds == test_y),
              mean(glm_preds == test_y),
              mean(lda_preds == test_y),
              mean(qda_preds == test_y),
              mean(loess_preds == test_y),
              mean(knn_preds == test_y),
              mean(rf_preds == test_y),
              mean(ensemble_preds == test_y))
data.frame(Model = models, Accuracy = accuracy)

