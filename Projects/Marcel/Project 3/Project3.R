library(ggplot2)
library(plyr)
library(dplyr)
library(ggpmisc)
library(GGally)
# This library is for calculating ROC-curves, AUC and
# confidence interval for AUc:
library(pROC)
# Hosmer-Lemeshow goodness of fit test:
library(ResourceSelection)
library(MASS) #for negative bin regression
Data <- read.delim("plasma.txt")
