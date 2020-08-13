# CART
# 8/13/2020

# Load packages
library(tidyverse)
library(rpart)
library(rpart.plot)


# Using high.mems
names(high.mems)
names(analysis.table)
str(high.mems$FinalPSC)
high.mems$FinalPSC <- as.factor(high.mems$FinalPSC)
high.mems$Cluster <- as.factor(high.mems$Cluster)

unique(high.mems$FinalPSC)

# rpart(formula, data=, method=,control=) where
# formula = outcome ~ predictor1+predictor2+predictor3+ect.
tree <- rpart(OldCluster ~ Elevation + Slope + AvgPrecip + MaxEff + HZUpperMaxEff + Depth + Clay15 + Clay30 + 
                FinalPSC + Eff0 + Eff15 + Eff30,
              method = "class", data = high.mems)
printcp(tree)

plot(tree, uniform = TRUE)
text(tree, use.n = FALSE, all = TRUE, cex = 0.5)



prp(tree)  
library(rattle)
fancyRpartPlot(tree)	

# try with all asigned
analysis.table.assigned <- read.csv("analysis.table.assigned.csv")
analysis.table.assigned <- select(analysis.table.assigned, -X)

analysis.table.assigned <- left_join(analysis.table.assigned, analysis.table)


tree <- rpart(Cluster ~ Elevation + Slope + AvgPrecip + MaxEff + HZUpperMaxEff + Depth + Clay15 + Clay30 + 
                FinalPSC + Eff0 + Eff15 + Eff30,
              method = "class", data = analysis.table.assigned)
printcp(tree)

plot(tree, uniform = TRUE)
text(tree, use.n = FALSE, all = TRUE, cex = 0.5)
