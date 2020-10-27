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

# With plants on high.mems
names(high.mems)
table(high.mems$Cluster)
vegtree <- rpart(Cluster ~ Achnatherum.B + Agropyron.B + Artemisia.frigida + Artemisia.nova + Artemisia.tridentata +
                   Atriplex + Bouteloua.B + Chrysothamnus + Elymus.B + Elymus.R + Gap2 + Gutierrezia + 
                   Juniperus.monosperma + Juniperus.scopulorum + Kraschenninikovia. + L + Muhlenbergia.B + 
                   Nox + Pinus.edulis + S + WL, minbucket = 6, method = "class", data = high.mems)



rpart.plot(vegtree, box.palette = 0, type = 5, cex = 0.7, extra = 8)
# rpart(formula, data=, method=,control=) where
# formula = outcome ~ predictor1+predictor2+predictor3+ect.
par(mfrow = c(1,1), xpd = NA)
tree <- rpart(Cluster ~ Elevation + Slope + AvgPrecip + Eff0 + Eff15 +
                PSCnumeric + TempMin + Latitude + Longitude,
              method = "class", data = high.mems)
printcp(tree)

plot(tree, uniform = TRUE)
text(tree, use.n = FALSE, all = TRUE, cex = 0.7)


rpart.plot(tree, cex = 0.7, extra = 5)
rpart.rules(tree, clip.facs  = TRUE)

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


# CART on treatments, all assigned
names(analysis.table.assigned)
unique(analysis.table.assigned$TreatCat)

firetreat <- filter(analysis.table.assigned, TreatCat == "F")
firetreat$Cluster <- as.factor(firetreat$Cluster)
firetreat$Site <- as.factor(firetreat$Site)

tree <- rpart(Cluster ~ Site + TimeSince, method = "class", data = firetreat)
plot(tree, uniform = TRUE)
text(tree, use.n = FALSE, all = TRUE, cex = 1)

rpart.plot(tree, cex = 0.7, extra = 5)
rpart.rules(tree, clip.facs  = TRUE)


# With forest groups, not significantly different
forest <- filter(sites.assigned.929, Cluster == 6 | Cluster == 7)
forest$Cluster <- as.factor(forest$Cluster)
names(forest)
forest <- select(forest, Cluster, Depth, AvgPrecip, Elevation, TempMin, SurfaceFrags:MaxFrags, L, WL, PH_30cm,
                 Clay0:PSC)

tree <- rpart(Cluster ~ ., method = "class", data = forest)
rpart.plot(tree, cex = 0.7, extra = 5)
rpart.rules(tree, clip.facs  = TRUE)


# Regression tree on sagebrush
names(sites.assigned.929)
sagebrush <- filter(sites.assigned.929, Artemisia.tridentata > 0)
sagebrush <- select(sagebrush, Artemisia.tridentata, Depth, AvgPrecip, Elevation, TempMin, SurfaceFrags:MaxFrags, L, WL, PH_30R,
                    Clay0:PSC)
tree <- rpart(Artemisia.tridentata ~ ., data = sagebrush)
rpart.plot(tree, cex = 0.7)
rpart.rules(tree, clip.facs  = TRUE)
# With ARTR2 as presence/absence
sagebrush <- mutate(sites.assigned.929, ARTR2 = ifelse(Artemisia.tridentata > 0, "Yes", "No"))
sagebrush <- select(sagebrush, ARTR2, Depth, AvgPrecip, Elevation, TempMin, SurfaceFrags:MaxFrags, PH_30R,
                    Clay0, Clay15, SandEst0, SandEst15, Eff0, Eff15, Frags0, Frags15, PSC)
tree <- rpart(ARTR2 ~ ., data = sagebrush)
rpart.plot(tree, cex = 0.7)
rpart.rules(tree, clip.facs  = TRUE)




# Tree on site concepts
sites <- select(sites.assigned.929, SiteGroup, Depth, AvgPrecip, Elevation, TempMin, SurfaceFrags:MaxFrags, PH_30R,
                Clay0:PSC)
sites$Site <- as.factor(sites$Site)
tree <- rpart(SiteGroup ~ ., data = sites, method = "class")
rpart.plot(tree, cex = 0.7, extra = 7)
rpart.rules(tree, clip.facs  = TRUE)

# For limy concepts
limy <- filter(sites, Site == 2 | Site == 4)
tree <- rpart(Site ~ ., data = limy, method = "class")
rpart.plot(tree, cex = 0.7, extra = 5)
rpart.rules(tree, clip.facs  = TRUE)


# Clusters
sites <- select(sites.assigned.929, Cluster, Depth, AvgPrecip, Elevation, TempMin, SurfaceFrags:MaxFrags, PH_30R,
                Clay0:PSC)
sites$Cluster <- as.factor(sites$Cluster)
tree <- rpart(Cluster ~ ., data = sites, method = "class")
rpart.plot(tree, cex = 0.7, extra = 7)
rpart.rules(tree, clip.facs  = TRUE)

# Site MLRA groups
mlra.sites <- select(sites.assigned.929, SiteGroup, Depth, AvgPrecip, Elevation, TempMin, Slope,
                     SurfaceFrags:MaxFrags, PH_30R,
                     Clay0, Clay15, SandEst0, SandEst15, Eff0, Eff15, Frags0, Frags15, PSC)
table(mlra.sites$SiteGroup)
tree <- rpart(SiteGroup ~ ., data = mlra.sites, method = "class")
rpart.plot(tree, cex = 0.7, extra = 7)
rpart.rules(tree, clip.facs  = TRUE)

table(sites.assigned.929$SiteGroup)


# For site groups, 10-26-20
temp <- filter(sites.assigned.107, Site == 2 | Site == 3 | Site == 5)
temp <- select(temp, Site, Depth, AvgPrecip, Elevation, TempMin, HZUpperMaxEff, MaxEff, PH_30R)
tree <- rpart(Site ~ ., data = temp, method = "class")
rpart.plot(tree, cex = 0.7, extra = 7)
rpart.rules(tree, clip.facs  = TRUE)

# Cart for treated sites, is treatment or site a better predictor?
temp <- select(treated, Cluster, SiteGroup, TreatName, TimeSince)
tree <- rpart(Cluster ~ ., data = temp, method = "class", minsplit = 20)
rpart.plot(tree, cex = 0.7, extra = 7)
rpart.rules(tree, clip.facs  = TRUE)
