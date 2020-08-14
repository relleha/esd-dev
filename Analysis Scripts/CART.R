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
high.mems$Eff0 <- as.factor(high.mems$Eff0)

unique(high.mems$FinalPSC)

high.mems <- high.mems %>%
  mutate(PSCnumeric = ifelse(FinalPSC == "clayey", "a",
                             ifelse(FinalPSC == "clayey-skeletal", "b",
                                    ifelse(FinalPSC == "coarse-loamy", "c",
                                           ifelse(FinalPSC == "coarse-silty", "d",
                                                  ifelse(FinalPSC == "fine", "e",
                                                         ifelse(FinalPSC == "fine-loamy", "f",
                                                                ifelse(FinalPSC == "fine-silty", "g",
                                                                       ifelse(FinalPSC == "loamy", "h",
                                                                              ifelse(FinalPSC == "loamy-skeletal", "i",
                                                                                     ifelse(FinalPSC == "very-fine", "j", "k")))))))))))

unique(high.mems$PSCnumeric)
high.mems$PSCnumeric <- as.factor(high.mems$PSCnumeric)
# rpart(formula, data=, method=,control=) where
# formula = outcome ~ predictor1+predictor2+predictor3+ect.
par(mfrow = c(1,1), xpd = NA)
tree <- rpart(Cluster ~ Elevation + Slope + AvgPrecip + Clay15 + Eff0 + 
                PSCnumeric + PH_30cm,
              method = "class", data = high.mems)
printcp(tree)

plot(tree, uniform = TRUE)
text(tree, use.n = FALSE, all = TRUE, cex = 0.7)


rpart.plot(tree, box.palette = 0, type = 5, cex = 0.7, extra = 8)

library(tree)
summary(tree(Cluster ~ Elevation + Slope + AvgPrecip + Clay15 + Eff0 + PH_30cm +
               PSCnumeric + PDIR + TPI, data = high.mems))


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
