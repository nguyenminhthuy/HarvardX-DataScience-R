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

data(tissue_gene_expression)

dim(tissue_gene_expression$x)

table(tissue_gene_expression$y)

# computes the Euclidean distance between each observation and stores it in the object d
d <- dist(tissue_gene_expression$x)

# Make a plot of all the distances using the image() function
image(as.matrix(d))




























