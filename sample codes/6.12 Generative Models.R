if(!require(dslabs)) install.packages("dslabs")
if(!require(tidyverse)) install.packages("tidyverse")
if(!require(caret)) install.packages("caret")
if(!require(lubridate)) install.packages("lubridate")
if(!require(purrr)) install.packages("purrr")
if(!require(pdftools)) install.packages("pdftools")
if(!require(broom)) install.packages("broom")
if(!exists("mnist")) mnist <- read_mnist()

library(dslabs)
library(tidyverse)
library(caret)
library(lubridate)
library(purrr)
library(pdftools)

data("tissue_gene_expression")

# set.seed(1993) #if using R 3.5 or earlier
set.seed(1993, sample.kind="Rounding") # if using R 3.6 or later

ind <- which(tissue_gene_expression$y %in% c("cerebellum", "hippocampus"))
y <- droplevels(tissue_gene_expression$y[ind])
x <- tissue_gene_expression$x[ind, ]
x <- x[, sample(ncol(x), 10)]

# Report the accuracy from the train() results (do not make predictions).
fit_lda <- train(x, y, method = "lda")
fit_lda$results["Accuracy"]

#--------------------------
# LDA fits two 10-dimensional normal distributions. Look at the fitted model by looking
# at the finalModel component of the result of train(). Notice there is a component 
# called means that includes the estimated means of both distributions. 
# Plot the mean vectors against each other and determine which predictors (genes) appear
# to be driving the algorithm.

# Which TWO genes appear to be driving the algorithm (i.e. the two genes with the highest means)?
  
t(fit_lda$finalModel$means) %>% 
  data.frame() %>%
  mutate(predictor_name = rownames(.)) %>%
  ggplot(aes(cerebellum, hippocampus, label = predictor_name)) +
  geom_point() +
  geom_text() +
  geom_abline()

# accuracy of QDA
fit_qda <- train(x, y, method = "qda")
fit_qda$results["Accuracy"]

# Which TWO genes drive the algorithm when using QDA instead of LDA (i.e. the two 
# genes with the highest means)?

t(fit_qda$finalModel$means) %>% 
  data.frame() %>%
  mutate(predictor_name = rownames(.)) %>%
  ggplot(aes(cerebellum, hippocampus, label = predictor_name)) +
  geom_point() +
  geom_text() +
  geom_abline()

#--------------------------
# One thing we saw in the previous plots is that the values of the predictors correlate
# in both groups: some predictors are low in both groups and others high in both groups. 
# The mean value of each predictor found in colMeans(x) is not informative or useful for
# prediction and often for purposes of interpretation, it is useful to center or scale
# each column. This can be achieved with the preProcess argument in train(). Re-run LDA
# with preProcess = "center". Note that accuracy does not change, but it is now easier 
# to identify the predictors that differ more between groups than based on the plot made in Q2.

# Which TWO genes drive the algorithm after performing the scaling?
fit_lda <- train(x, y, method = "lda", preProcess = "center")
fit_lda$results["Accuracy"]

t(fit_lda$finalModel$means) %>% 
  data.frame() %>%
  mutate(predictor_name = rownames(.)) %>%
  ggplot(aes(predictor_name, hippocampus)) +
  geom_point() +
  coord_flip()

# For further exploration of the data, you can plot the predictor values for the two 
# genes with the largest differences between the two groups in a scatter plot to see 
# how they appear to follow a bivariate distribution as assumed by the LDA and QDA 
# approaches, coloring the points by the outcome, using the following code:
d <- apply(fit_lda$finalModel$means, 2, diff)
ind <- order(abs(d), decreasing = TRUE)[1:2]
plot(x[, ind], col = y)

#---------------------------------
# Repeat the LDA analysis but using all tissue types
data("tissue_gene_expression")

# set.seed(1993) # if using R 3.5 or earlier
set.seed(1993, sample.kind="Rounding") # if using R 3.6 or later

y <- tissue_gene_expression$y
x <- tissue_gene_expression$x
x <- x[, sample(ncol(x), 10)]

# What is the accuracy using LDA?
fit_lda <- train(x, y, method = "lda", preProcess = c("center"))
fit_lda$results["Accuracy"]





