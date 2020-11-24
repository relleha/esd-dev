# Looking at MLRA Boundaries
# 11/24/20

# Setwd
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")
# Load packages
library(tidyverse)

# Read in data
sites.assigned.1030 <- read.csv("sites.assigned.1030.csv")
sites.assigned.1030 <- select(sites.assigned.1030, -X)


# Group by MLRA 
sites.assigned <- sites.assigned.1030 %>%
  mutate(MLRAGroup = ifelse(SiteGroup == "1: Gorge Rim" | SiteGroup == "2: Mesic Alkaline Plains" | 
                              SiteGroup == "5: Mesic Loamy Plains", "36 Flat",
                            ifelse(SiteGroup == "3: Frigid Alkaline Plains" | SiteGroup == "6: Frigid Loamy Plains" |
                                     SiteGroup == "11: Rock Outcrop", "51 Flat",
                                   ifelse(SiteGroup == "7: Alluvial Fan" | SiteGroup == "8: Shallow Footslopes" |
                                            SiteGroup == "9: Deep Footslopes" | SiteGroup == "10: Volcanic Cones",
                                          "36 Cones",
                                          ifelse(SiteGroup == "4: Fan Remnant", "48 Flat", NA)))))
temp <- filter(sites.assigned, is.na(MLRAGroup))
temp <- filter(sites.assigned, SiteGroup == "11: Rock Outcrop" & MLRA != 51)


# Boxplot of elevation, precip, etc
library(ggplot2)
sites.assigned %>%
  ggplot(aes(x = as.factor(MLRAGroup), y = AvgPrecip, fill = as.factor(MLRAGroup))) +
  geom_boxplot() +
  scale_fill_manual(values = c("darkgreen", "goldenrod2", "darkslateblue", "darkslategray3")) +
  geom_jitter()

# Separate by abiotic values and see how well they separate
sites.assigned <- sites.assigned %>%
  mutate(MLRAGroup = ifelse(Elevation > 2275 & AvgPrecip > 299, 1,
                            ifelse(Elevation < 2444 & AvgPrecip > 291 & AvgPrecip < 351, 2,
                                   ifelse(Elevation > 2267 & Elevation < 2521 & AvgPrecip < 357, 3, NA))))
table(sites.assigned$MLRAGroup)


# CART on MLRAs
library(rpart)
library(rpart.plot)

sites.assigned$MLRAGroup <- as.factor(sites.assigned$MLRAGroup)
names(sites.assigned)
temp <- select(sites.assigned, MLRAGroup, AvgPrecip, Elevation, PH_30cm, HZUpperMaxEff, TempMin)
str(temp$Elevation)
temp$HZUpperMaxEff <- as.numeric(temp$HZUpperMaxEff)
temp$TempMin <- as.numeric(temp$TempMin)
tree <- rpart(MLRAGroup ~ ., 
              data = temp,
              method = "class")

rpart.plot(tree, cex = 0.7, extra  = 0)
rpart.rules(tree, clip.facs  = TRUE)
