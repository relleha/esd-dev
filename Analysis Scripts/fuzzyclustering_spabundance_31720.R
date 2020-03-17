# Whole area fuzzies


library(tidyverse)
library(vegan)
library(cluster)

# Read in full species analysis table, subset to monument, with treatments, indicators, etc. attached
analysis.table <- read.csv("analysis.table.gen.csv")
analysis.table <- select(analysis.table, -X)

# Build veg matrix
# Convert to presence absence to keep only species present in > 1 plot
names(analysis.table)
fg.count <- select(analysis.table, ID, Abies:Yucca, S, Gap2)
fg.count <- gather(fg.count, key = "Species", value = "percent", Abies:Gap2)
fg.count <- mutate(fg.count, percent = ifelse(percent == 0, 0, 1))
fg.count <- fg.count %>%
  filter(percent == 1) %>%
  group_by(Species) %>%
  tally()
fg.count <- filter(fg.count, n > 1)

fg.foliar <- analysis.table %>%
  select(ID, Abies:Yucca, S, Gap2) %>%
  gather(key = "Species", value = "Percent", Abies:Gap2)
fg.foliar <- subset(fg.foliar, fg.foliar$Species %in% fg.count$Species)
fg.foliar <- spread(fg.foliar, key = "Species", value = "Percent")
fg.foliar <- select(fg.foliar, -ID)
colSums(fg.foliar)
fg.foliar.dist <- vegdist(fg.foliar, method = "bray", binary = FALSE)

names(analysis.table)
env <- dplyr::select(analysis.table, Elevation, Slope, AvgPrecip, Depth, PH_30cm, OC_5cm, Depth,
                     MaxEff, HZUpperMaxEff, Clay_30cm)

# PCoA on functional groups
vegPCA <- cmdscale(fg.foliar.dist)
ordiplot(vegPCA, type = "text")
fit <- envfit(vegPCA, fg.foliar, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
fit
plot(fit, p.max = 0.05, col = "red")
fit <- envfit(vegPCA, env, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
fit
plot(fit, p.max = 0.05, col = "blue")



# Test for cluster number
library(labdsv)
fg.KM.cascade <- cascadeKM(fg.foliar.dist, inf.gr = 3, sup.gr = 20, iter = 100, criterion = "ssi")
plot(fg.KM.cascade, sortg = TRUE)
library(NbClust)
NbClust(fg.foliar, diss = fg.foliar.dist, distance = NULL, min.nc = 3, max.nc = 20, method = "kmeans", index = "all")
par(mfrow=c(1,1))


# Fuzzy clustering
veg.fanny <- fanny(fg.foliar.dist, k = 16, memb.exp = 1.2, maxit = 1000)
# Display's Dunn's partition coefficient (low coeff = very fuzzy, near 1 = crisp)
veg.fanny$coeff
# Build a dataframe of membership values
fanny.mems <- as.data.frame(veg.fanny$membership)
# Ordination
clusplot(veg.fanny, lines = 0, labels = 3, plotchar = FALSE, col.text = "black", cex.text = 0.9)


# Or, with ordiplot
colors <- c("darkseagreen4", "palevioletred1", "steelblue2", "darkseagreen1",  "lightskyblue1",
            "indianred3", "tan3", "royalblue3", "snow4", "tan4", "indianred4",
            "darkseagreen3", "pink1", "orchid3", "royalblue4", "orchid4")
# Plot colors
plot(1:16, 1:16, col= colors, pch= 19, cex=3, xlab="", ylab="")
axis(1, seq(0,16,1))
# Ordinate
ordiplot(vegPCA, main = "Fuzzy Clusters - Plant Abundance")
stars(veg.fanny$membership, locatio = vegPCA, draw.segm = TRUE, add = TRUE, scale = FALSE, len = 0.12, 
      col.segments = colors)
ordispider(vegPCA, veg.fanny$clustering, col = "gray", label = T)
# Vectors
fit <- envfit(vegPCA, fg.foliar, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
plot(fit, p.max = 0.05, col = "blue")
fit
env <- dplyr::select(analysis.table, Elevation, AvgPrecip, TempMin, PH_30cm, BD_5cm,
                     Depth)
inds <- dplyr::select(analysis.table, L, TL, WL, SS_NC, SS_C, SS_T, Gap1, Gap2, S)
fit <- envfit(vegPCA, env, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
plot(fit, p.max = 0.05, col = "blue", cex = 1.2)
fit
legend("topright", legend = paste("Cluster", 1:6),
       col = colors, pt.bg = colors, bty = "n", pch = 21)




# Assign plots by top membership value
topmems <- fanny.mems %>%
  mutate(ID = rownames(fanny.mems)) %>%
  gather(Cluster, MemVal, V1:V16) %>%
  group_by(ID) %>%
  arrange(MemVal) %>%
  slice(which.max(MemVal)) %>%
  ungroup() %>%
  arrange(Cluster, MemVal)
str(analysis.table)
topmems$ID <- as.numeric(topmems$ID)
analysis.table$ID <- as.numeric(analysis.table$ID)
topmems<- inner_join(topmems, analysis.table)
topmems$MLRA <- as.factor(topmems$MLRA)
# Revise cluster number
names(topmems)
names(topmems)[names(topmems)=="Cluster"] <- "OldCluster"
topmems <- mutate(topmems, Cluster = ifelse(OldCluster == "V1", 1,
                                            ifelse(OldCluster == "V2", 10,
                                                   ifelse(OldCluster == "V3", 15, 
                                                          ifelse(OldCluster == "V4", 3, 
                                                                 ifelse(OldCluster == "V5", 16,
                                                                        ifelse(OldCluster == "V6", 9,
                                                                               ifelse(OldCluster == "V7", 7,
                                                                                      ifelse(OldCluster == "V8", 14,
                                                                                             ifelse(OldCluster == "V9", 12,
                                                                                                    ifelse(OldCluster == "V10", 6,
                                                                                                           ifelse(OldCluster == "V11", 8, 
                                                                                                                  ifelse(OldCluster == "V12", 2, 
                                                                                                                         ifelse(OldCluster == "V13", 11,
                                                                                                                                ifelse(OldCluster == "V14",5,
                                                                                                                                       ifelse(OldCluster == "V15", 13, 4))))))))))))))))







write.csv(topmems, "topmems.gen.csv")


high.mems <- filter(topmems, MemVal > 0.6)
low.mems <- filter(topmems, MemVal < 0.6)
write.csv(high.mems, "highmems.gen.csv")
write.csv(low.mems, "lowmems.gen.csv")
# 139 are high (65%)
# 74 low (35%)

