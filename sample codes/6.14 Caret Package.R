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

library(dslabs)
library(tidyverse)
library(caret)
library(lubridate)
library(purrr)
library(pdftools)
library(randomForest)

set.seed(1991, sample.kind = "Rounding") # if using R 3.6 or later
data("tissue_gene_expression")

# Try out cp values of seq(0, 0.1, 0.01). Plot the accuracies to report the results
# of the best model.
fit <- with(tissue_gene_expression, 
            train(x, y, method = "rpart",
                  tuneGrid = data.frame(cp = seq(0, 0.1, 0.01))))

ggplot(fit)

#-------------------------------------
# Note that there are only 6 placentas in the dataset. By default, rpart requires 20 
# observations before splitting a node. That means that it is difficult to have a node
# in which placentas are the majority. Rerun the analysis you did in Q1 with caret::train(), 
# but this time with method = "rpart" and allow it to split any node by using the argument 
# control = rpart.control(minsplit = 0). Look at the confusion matrix again to determine
# whether the accuracy increases. Again, set the seed to 1991.

# What is the accuracy now?
# set.seed(1991) # if using R 3.5 or earlier
set.seed(1991, sample.kind = "Rounding") # if using R 3.6 or later

fit_rpart <- with(tissue_gene_expression, 
                  train(x, y, method = "rpart",
                        tuneGrid = data.frame(cp = seq(0, 0.10, 0.01)),
                        control = rpart.control(minsplit = 0)))
ggplot(fit_rpart)

confusionMatrix(fit_rpart)

#-------------------------------------
# Which gene is at the first split?
plot(fit_rpart$finalModel)
text(fit_rpart$finalModel)















