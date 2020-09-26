# Whole area fuzzies


# From BIOENV in other script (with genus/trait groups)
# Correlation of 0.511 with Elevation, Slope, AvgPrecip, Depth, PH_30cm, BD_5cm, KSat_surf, OC_5cm (soil not included in dissimilarity matrix)
# When S is included in dissimilarity matrix, correlation is lower (0.24) and there are 5 parameters: Elevation, AvgPrecip, MaxEff, PH_30cm, KSat_surf
# Why would fuzzy clustering produce higher membership values (less fuzziness) with same paramters but lower bioenv corr when soils are included?


# Work desktop
# setwd("C:\\Users\\aheller\\Desktop\\ESDs\\Analysis\\esd-dev\\Tables")

setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")


library(tidyverse)
library(vegan)
library(cluster)

# Note from 1/31/20: abiotics more predictive it seems (in partition) when S not included...
# Note from 2/3/2020: use high.mem.gen tables to keep building STMs in working storyboard


# Read in full species analysis table, subset to monument, with treats, indicators, etc. attached
analysis.table <- read.csv("analysis.table.gen.csv")
names(analysis.table)
analysis.table <- select(analysis.table, PrimaryKey, ID, PlotID, State, County, AvgPrecip, Slope, Elevation, Longitude,
                         Latitude, Year, MLRA, PDIR, TempMin, HZUpperMaxEff, MaxEff, Depth, L, S, WL, Gap2, TreatType:TreatCat,
                         PH_30cm)

analysis.table <- left_join(analysis.table, soildata.newvars)
sprich.foliar.comb <- read.csv("sprich.foliar.comb2019.csv")
sprich.foliar.comb <- subset(sprich.foliar.comb2019, sprich.foliar.comb2019$PrimaryKey %in% analysis.table$PrimaryKey)
analysis.table <- left_join(analysis.table, sprich.foliar.comb)
analysis.table <- na.omit(analysis.table)


# Build veg matrix
# Convert to presence absence to keep only species present in > 1 plot
names(analysis.table)
fg.count <- select(analysis.table, ID, Abies:Yucca, S, Gap2, L, WL)
fg.count <- gather(fg.count, key = "Species", value = "percent", Abies:WL)
fg.count <- mutate(fg.count, percent = ifelse(percent == 0, 0, 1))
fg.count <- fg.count %>%
  filter(percent == 1) %>%
  group_by(Species) %>%
  tally()
fg.count <- filter(fg.count, n > 2)

fg.foliar <- analysis.table %>%
  select(ID, Abies:Yucca, S, Gap2, L, WL) %>%
  gather(key = "Species", value = "Percent", Abies:WL)
fg.foliar <- subset(fg.foliar, fg.foliar$Species %in% fg.count$Species)
fg.foliar <- spread(fg.foliar, key = "Species", value = "Percent")
fg.foliar <- select(fg.foliar, -ID)
colSums(fg.foliar)


# Woody plants over 100: frigida, nova, tridentata, chrysothamnus, ericameria, gutierrezia, mono and scop, winterfat,
# pied, so chrysothamnus is hte only one that would need justification (for not being species specific)
# With soil is saved as dataframe
# write.csv(fg.foliar, "fg.foliar.gen.s.csv")
fg.foliar.dist <- vegdist(fg.foliar, method = "bray", binary = FALSE)


names(analysis.table)
env <- dplyr::select(analysis.table, Elevation, Slope, AvgPrecip, Depth, Clay15, Clay30, Frags0, Frags15, Frags30,
                     Eff0, Eff15, Eff30, HZUpperMaxEff)

# PCoA on functional groups
vegPCA <- cmdscale(fg.foliar.dist, k = 2, eig = TRUE)
vegPCA$GOF
vegPCA <- cmdscale(fg.foliar.dist)
ordiplot(vegPCA, type = "text")
fit <- envfit(vegPCA, fg.foliar, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
fit
plot(fit, p.max = 0.01, col = "red")
fit <- envfit(vegPCA, env, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
fit
plot(fit, p.max = 0.05, col = "blue")


# Test cluster number metrics
library(labdsv)
fg.KM.cascade <- cascadeKM(fg.foliar.dist, inf.gr = 3, sup.gr = 20, iter = 100, criterion = "ssi")
plot(fg.KM.cascade, sortg = TRUE)
library(NbClust)
NbClust(fg.foliar, diss = fg.foliar.dist, distance = NULL, min.nc = 3, max.nc = 20, method = "kmeans", index = "all")
par(mfrow=c(1,1))


# Fuzzy clustering
# Going with 5 as indicated by diagnostics, because we don't know soil series
veg.fanny <- fanny(fg.foliar.dist, k = 16, memb.exp = 1.15, maxit = 1000)
# Display's Dunn's partition coefficient (low coeff = very fuzzy, near 1 = crisp)
veg.fanny$coeff
# Build a dataframe of membership values
fanny.mems <- as.data.frame(veg.fanny$membership)
fanny.mems <- fanny.mems %>%
  mutate_if(is.numeric, round, digits = 3)
# May be better to rename clusters later...matching analysis table and topmems works when clusters are not renamed
# fanny.mems <- rename(fanny.mems, V1 = V1, V2 = V12, V3 = V4, V4 = V16, V5 = V14, V6 = V10, V7 = V7,
#V8 = V11, V9 = V6, V10 = V2, V11 = V13, V12 = V9, V13 = V15, V14 = V8,
#V15 = V3, V16 = V5)
# Ordination
clusplot(veg.fanny, lines = 0, labels = 3, plotchar = FALSE, col.text = "black", cex.text = 0.9)


# Or, with ordiplot
colors <- c("darkseagreen4", "palevioletred1", "steelblue2", "darkseagreen1",  "lightskyblue1",
            "indianred3", "tan3", "royalblue3", "snow4", "tan4", "indianred4",
            "darkseagreen3", "pink1", "orchid3", "royalblue4", "orchid4", "black", "yellow", "orange")
# Plot colors
plot(1:16, 1:16, col= colors, pch= 19, cex=3, xlab="", ylab="")
axis(1, seq(0,16,1))
# Ordinate
par(mfrow=c(1,1))
ordiplot(vegPCA, main = "Fuzzy Clusters - Plant Abundance")
stars(veg.fanny$membership, locatio = vegPCA, draw.segm = TRUE, add = TRUE, scale = FALSE, len = 0.15, 
      col.segments = colors)
ordispider(vegPCA, veg.fanny$clustering, col = "gray", label = T, cex = 0.8)




# Assign plots by top membership value
topmems <- fanny.mems %>%
  mutate(ID = rownames(fanny.mems))%>%
  gather(Cluster, MemVal, V1:V16) %>%
  group_by(ID) %>%
  arrange(MemVal) %>%
  slice(which.max(MemVal)) %>%
  ungroup() %>%
  arrange(Cluster, MemVal)
str(analysis.table)
topmems$ID <- as.numeric(topmems$ID)
analysis.table <- mutate(analysis.table, ID = rownames(analysis.table))
analysis.table$ID <- as.numeric(analysis.table$ID)
topmems<- inner_join(topmems, analysis.table)
# QC, make sure id's linked properly between topmems and analysis.table
temp <- topmems %>%
  filter(Cluster == "V7") %>%
  select(ID:PrimaryKey, Pinus.edulis) 
temp <- filter(topmems, Pinus.edulis > 10)

high.mems <- filter(topmems, MemVal > 0.6)
low.mems <- filter(topmems, MemVal < 0.61)


# Summaries of species
# Look at summary statistics for each cluster
names(high.mems)
table(high.mems$Cluster)
high.mem.sums <- high.mems %>%
  dplyr::select(Abies:Yucca, S, Gap2, L, WL, Cluster) %>%
  gather(Species, MeanCover, Abies:WL, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(mean))

high.mems.min <- high.mems %>%
  dplyr::select(Abies:Yucca, S, Gap2, L, WL, Cluster) %>%
  gather(Species, MinCover, Abies:WL, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(min))

high.mems.max <- high.mems %>%
  dplyr::select(Abies:Yucca, S, Gap2, L, WL, Cluster) %>%
  gather(Species, MaxCover, Abies:WL, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(max))


# Join summary tables
high.mem.sums <- high.mem.sums %>%
  inner_join(high.mems.min) %>%
  inner_join(high.mems.max) %>%
  filter(MeanCover > 0 | MinCover > 0 | MaxCover > 0)
write.csv(high.mem.sums, "high.mem.sums.16.litters.sprichcomb.csv")
