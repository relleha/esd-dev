# Looking at MLRA Boundaries
# 11/24/20

# Setwd
setwd("C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables")
# Load packages
library(tidyverse)

# Read in data
sites.assigned.1030 <- read.csv("sites.assigned.12320.csv")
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
              method = "class", minbucket = 20)

rpart.plot(tree, cex = 0.7, extra  = 0)
rpart.rules(tree, clip.facs  = TRUE)
# This produces kind of a nice tree? On PH twice, and temp min. Each group is a terminal node. 


# Separate by abiotic values and see how well they separate
flat36 <- filter(sites.assigned, MLRAGroup == "36 Flat")
cones36 <- filter(sites.assigned, MLRAGroup == "36 Cones")
flat51 <- filter(sites.assigned, MLRAGroup == "51 Flat")
flat48 <- filter(sites.assigned, MLRAGroup == "48 Flat")
table(flat36$Cluster)
table(cones36$Cluster)
table(flat51$Cluster)
table(flat48$Cluster)

names(flat36)
flat36tree <- select(flat36, Cluster, Slope, Northness, Eastness, SurfaceFrags, MaxEff,
                     HZUpperMaxEff, Depth, R, PSC)
flat36tree$Cluster <- as.factor(flat36tree$Cluster)
tree <- rpart(Cluster ~ ., 
              data = flat36tree,
              method = "class")

rpart.plot(tree, cex = 0.7, extra  = 0)
rpart.rules(tree, clip.facs  = TRUE)

write.csv(flat36, "flat36.csv")
write.csv(flat51, "flat51.csv")
write.csv(flat48, "flat48.csv")
write.csv(cones36, "cones36.csv")

# PSCn isn't working for 36 flat
table(cones36$PSCn)
table(flat36$PSCn)

# Stack graph of clusters by pscn
clusters.pscs <- flat36 %>%
  group_by(Cluster, PSCn) %>%
  summarise(Count = n())

clusters.pscs$Cluster <- as.factor(clusters.pscs$Cluster)

ggplot(clusters.pscs, aes(fill = Cluster, y = Count, x = PSCn)) +
  geom_bar(position = "stack", stat = 'identity') + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "indianred4", 
                               "indianred3", 
                             "palevioletred1", "pink1", "royalblue4", "royalblue3",
                             "steelblue2", "lightskyblue1"))
# Sort of shows western wheatgrass dominated sites primarily on fine and loamy soils
# Sagebrush on all
# Bunchgrasses all but sandy shallow and sandy skeletal
clusters.pscs <- flat51 %>%
  group_by(Cluster, PSCn) %>%
  summarise(Count = n())
clusters.pscs$Cluster <- as.factor(clusters.pscs$Cluster)
ggplot(clusters.pscs, aes(fill = Cluster, y = Count, x = PSCn)) +
  geom_bar(position = "stack", stat = 'identity') + 
  scale_fill_manual(values = c("plum4",
                               "plum3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1","royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1",
                               "black"))
# Not much pattern for flat51

clusters.pscs <- flat48 %>%
  group_by(Cluster, PSCn) %>%
  summarise(Count = n())
clusters.pscs$Cluster <- as.factor(clusters.pscs$Cluster)
ggplot(clusters.pscs, aes(fill = Cluster, y = Count, x = PSCn)) +
  geom_bar(position = "stack", stat = 'identity') + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1","indianred4", 
                               "palevioletred1", "snow4", "royalblue4", "royalblue3",
                               "lightskyblue1","gray"))
# Not much pattern

clusters.pscs <- cones36 %>%
  group_by(Cluster, PSCn) %>%
  summarise(Count = n())
clusters.pscs$Cluster <- as.factor(clusters.pscs$Cluster)
ggplot(clusters.pscs, aes(fill = Cluster, y = Count, x = PSCn)) +
  geom_bar(position = "stack", stat = 'identity') + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", 
                               "tan4", "tan3", "indianred4",
                               "palevioletred1", "pink1", "royalblue3",
                               "steelblue2", "goldenrod3", "darkorange1"))
