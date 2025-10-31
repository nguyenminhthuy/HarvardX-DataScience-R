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

data("tissue_gene_expression")
dim(tissue_gene_expression$x)

# Which tissue is in a cluster by itself?
pc <- prcomp(tissue_gene_expression$x)
data.frame(pc_1 = pc$x[,1], pc_2 = pc$x[,2], 
           tissue = tissue_gene_expression$y) %>%
  ggplot(aes(pc_1, pc_2, color = tissue)) +
  geom_point()

# What is the correlation?
avgs <- rowMeans(tissue_gene_expression$x)
data.frame(pc_1 = pc$x[,1], avg = avgs, 
           tissue = tissue_gene_expression$y) %>%
  ggplot(aes(avgs, pc_1, color = tissue)) +
  geom_point()

cor(avgs, pc$x[,1])

# We see an association with the first PC and the observation averages. Redo the PCA but 
# only after removing the center. 
x <- with(tissue_gene_expression, sweep(x, 1, rowMeans(x)))
pc <- prcomp(x)
data.frame(pc_1 = pc$x[,1], pc_2 = pc$x[,2], 
           tissue = tissue_gene_expression$y) %>%
  ggplot(aes(pc_1, pc_2, color = tissue)) +
  geom_point()

# For the first 10 PCs, make a boxplot showing the values for each tissue.
# For the 7th PC, which two tissues have the greatest median difference?
for(i in 1:10){
    boxplot(pc$x[,i] ~ tissue_gene_expression$y, main = paste("PC", i))
}

plot(summary(pc)$importance[3,])

# Make a hierarchical clustering plot and add the tissue types as labels.
# You will observe multiple branches.
# Which tissue type is in the branch farthest to the left?
h <- hclust(d)
plot(h)

# Select the 50 most variable genes. Make sure the observations show up in the columns, 
# that the predictor are centered, and add a color bar to show the different tissue types.
# Hint: use the ColSideColors argument to assign colors. Also, use 
# col = RColorBrewer::brewer.pal(11, "RdBu") for a better use of colors.

if(!require(RColorBrewer)) install.packages("RColorBrewer")
library(RColorBrewer)
sds <- matrixStats::colSds(tissue_gene_expression$x)
ind <- order(sds, decreasing = TRUE)[1:50]
colors <- brewer.pal(7, "Dark2")[as.numeric(tissue_gene_expression$y)]
heatmap(t(tissue_gene_expression$x[,ind]), 
        col = brewer.pal(11, "RdBu"), 
        scale = "row", ColSideColors = colors)













