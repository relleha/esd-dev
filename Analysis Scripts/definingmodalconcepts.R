# This script uses the analysis.table file generated from LMF and AIM data to establish vegetation community 
# modal concepts using fuzzy cluster analysis and ordination. 

# Set working directory and load packages
setwd("C:\\Users\\aheller\\Documents\\Analysis\\ESD-DEV-TOOL\\Tables")
library(tidyverse)
library(vegan)
library(cluster)

# Read in analysis.table, if not loaded
analysis.table <- read.csv("analysis.table.csv")
analysis.table <- select(analysis.table, -X)

# NAs now omitted in "build analysis table"
# Analyses can't handle NA values
# If there are columns that have produced a lot of NAs that aren't desired for this part of the analysis, get rid of them
# An then omit NA values
# na_count <-sapply(analysis.table, function(y) sum(length(which(is.na(y)))))
# na_count <- data.frame(na_count)
# na_count <- arrange(na_count, descending = TRUE)
# Replace NAs or omit rows with NA values
# analysis.table <- na.omit(analysis.table)
names(analysis.table)
# Give each row an ID column (rownumber)
analysis.table <- mutate(analysis.table, ID = rownames(analysis.table))
analysis.table$ID <- as.numeric(analysis.table$ID)

temp <- select(analysis.table, ID, PrimaryKey, PlotID, S, Gap1, Gap2)
str(temp)

# Build vegetation bray-curtis matrix
# Percent bare soil and proportion of large canopy gaps are included
# First convert foliar data to presence-absence and count occurence 
# to eliminate functional groups present in only one plot
fg.count <- analysis.table %>%
  select(ID, Abies:Yucca, S, Gap2) %>%
  gather(key = "Species", value = "percent", Abies:Gap2) %>%
  mutate(percent = ifelse(percent == 0, 0, 1)) %>%
  filter(percent == 1) %>%
  group_by(Species) %>%
  tally() %>%
  filter(n > 1)
# Build matrix
fg.foliar <- analysis.table %>%
  select(ID, Abies:Yucca, S, Gap2) 
# Convert to tall table
fg.foliar <-gather(fg.foliar, key = "Species", value = "Percent", Abies:Gap2)
# Remote rows with NAs present
fg.foliar <- na.omit(fg.foliar)
# Subset to keep groups with count > 1
fg.foliar <- fg.foliar %>%
  subset(fg.foliar$Species %in% fg.count$Species) %>%
  spread(key = "Species", value = "Percent") %>%
  select(-ID)
# Print column sums - do these look correct?
colSums(fg.foliar)
# Convert to a bray-curtis dissimilarity matrix
fg.foliar.dist <- vegdist(fg.foliar, method = "bray", binary = FALSE)
# Run a PCoA on functional groups and structural indicators
vegPCA <- cmdscale(fg.foliar.dist, k = 2)
# View ordination
ordiplot(vegPCA, type = "text")
# Look at functional group correlation with ordination axes and plot over ordination
fit <- envfit(vegPCA, fg.foliar, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
fit
plot(fit, p.max = 0.05, col = "red")
# Look at environmental variable correlation with ordination axes
# First, create a matrix of environmental variables
names(analysis.table)
env <- select(analysis.table, Elevation, Slope, AvgPrecip, Depth, Clay15, Clay30, Eff0,
              Eff15, TreatCat, PSC)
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
# Start with number of clusters indicated by cluster metrics (k)
# Adjust fuzziness/crispness with membership exponent approaching 2 for fuzzier classification
veg.fanny <- fanny(fg.foliar.dist, k = 16, memb.exp = 1.2, maxit = 1000, keep.diss = TRUE)
# Display's Dunn's partition coefficient (low coeff = very fuzzy, near 1 = crisp)
veg.fanny$coeff
# Build a dataframe of membership values
fanny.mems <- as.data.frame(veg.fanny$membership)
fanny.mems <- fanny.mems %>%
  mutate_if(is.numeric, round, digits = 3)
# Ordination of clusters
clusplot(veg.fanny, lines = 0, labels = 3, plotchar = FALSE, col.text = "black", cex.text = 0.9)
# Or, with ordiplot
colors <- c("darkseagreen4", "palevioletred1", "steelblue2", "darkseagreen1",  "lightskyblue1",
            "indianred3", "tan3", "royalblue3", "snow4", "tan4", "indianred4",
            "darkseagreen3", "pink1", "orchid3", "royalblue4", "orchid4")
# Ordinate
ordiplot(vegPCA, main = "Fuzzy Clusters - Plant Abundance")
stars(veg.fanny$membership, locatio = vegPCA, draw.segm = TRUE, add = TRUE, scale = FALSE, len = 0.12, 
      col.segments = colors)
ordihull(vegPCA, veg.fanny$clustering, col = "gray")
ordispider(vegPCA, veg.fanny$clustering, col = "gray", label = T)
# Vectors
fit <- envfit(vegPCA, fg.foliar, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
plot(fit, p.max = 0.05, col = "blue")


# Assign plots to clusters by top membership value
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
topmems<- inner_join(topmems, analysis.table)
# This process relies on the ID column, created from row numbers, to link plots to clustering results
# Unfortunately, no uniquely identifying information carries through the tables derived from clustering results
# However, you can look at the plot (clusplot results) and see plot numbers and cluster boundaries
# It's important to crossreference the ID column in topmems and clusplot plot to make sure that the monitoring plots
# clearly within the same clusplot boundaries have been assigned to the same cluster
# Also, filter by a very distinct species to be sure that those plots have been clustered together
# QC, make sure id's linked properly between topmems and analysis.table

# Here, checking cluster 3 as the envfit vectors indicate that V3 should coincide with high cover of PIED
clustercheck <- topmems %>%
  filter(Cluster == "V3") %>%
  select(ID:PrimaryKey, Pinus.edulis) 

# Save to csv, once validated
write.csv(topmems, "topmems.csv")

# Separate plots that have high membership values to a cluster from "fuzzy" plots
high.mems <- filter(topmems, MemVal > 0.6)
low.mems <- filter(topmems, MemVal < 0.6)
# What is the percentage of plots with high membership values vs. percentage of fuzzy plots?
(138*100)/212
# 138 are high (65%)
(74*100)/212
# 74 low (35%)
# Save to csv
write.csv(high.mems, "highmems.csv")
write.csv(low.mems, "lowmems.csv")

###### CREATE MODAL CONCEPTS 
# Summarize minima, maxima, and mean functional group covers 
# for each cluster based on plots with high membership value (> 0.6)
# Fuzzy plots will be compared to these modal concepts after they are defined
# Gather means
high.means <- high.mems %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster) %>%
  gather(Species, MeanCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(mean))
# Gather minima
high.mins <- high.mems %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster) %>%
  gather(Species, MinCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(min))
# Gather maxima
high.maxs <- high.mems %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster) %>%
  gather(Species, MaxCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(max))
# Join summary tables
high.sums <- high.means %>%
  inner_join(high.mins) %>%
  inner_join(high.maxs) %>%
  filter(MeanCover > 0 | MinCover > 0 | MaxCover > 0) %>%
  mutate_if(is.numeric, round, digits = 2)
# Save to csv
write.csv(high.sums, "high.sums.csv")

# Calculate frequency of occcurence
# Read in functional group presence table derived from species richness
sprich <- read.csv("sprich.wide.csv")
sprich <- select(sprich, -X)
# Subset to plots with high membership values
sprich.high <- subset(sprich, sprich$PrimaryKey %in% high.mems$PrimaryKey)
# Extract clusters and join with primary keys 
high.clusters <- select(high.mems, PrimaryKey, Cluster)
sprich.high <- left_join(sprich.high, high.clusters)
# Display plots per cluster - this will be the divisor for each cluster
table(high.mems$Cluster)
high.freq <- sprich.high %>%
  dplyr::select(Cluster, Achnatherum.B:Yucca) %>%
  gather(Group, Count, Achnatherum.B:Yucca) %>%
  filter(Count > 0) %>%
  select(-Count) %>%
  group_by(Cluster, Group) %>%
  summarize(Count = n()) %>%
  mutate(Frequency = ifelse(Cluster == "V1", (Count*100)/4,
                            ifelse(Cluster == "V2" | Cluster == "V4", (Count*100)/11,
                                   ifelse(Cluster == "V3" | Cluster == "V13", (Count*100)/14,
                                          ifelse(Cluster == "V5" | Cluster == "V6", (Count*100)/10,
                                                 ifelse(Cluster == "V7" | Cluster == "V8" | Cluster == "V11",
                                                                                          (Count*100)/9,
                                                        ifelse(Cluster == "V10" | Cluster == "V16", (Count*100)/5,
                                                               ifelse(Cluster == "V12", (Count*100)/8,
                                                                      ifelse(Cluster == "V9" | Cluster == "V14", 
                                                                                          (Count*100)/6,
                                                                             ifelse(Cluster == "V15", (Count*100)/7, NA)))))))))) %>%
  select(-Count) %>%
  mutate_if(is.numeric, round, digits = 0)
# Save to csv
write.csv(high.freq, "high.freq.csv")


###### SUMMARIZE ABIOTIC VARIABLES ACROSS HIGH MEMBERSHIP PLOTS
names(high.mems)
high.abiotics <- high.mems %>%
  group_by(Cluster) %>%
  summarise(MinElevation = min(Elevation),
            MaxElevation = max(Elevation),
            MinPrecip = min(AvgPrecip),
            MaxPrecip = max(AvgPrecip),
            MinSlope = min(Slope),
            MaxSlope = max(Slope),
            MinDepth = min(Depth),
            MaxDepth = max(Depth),
            MinR = min(R),
            MaxR = max(R)) 


###### LOOKING MORE CLOSELY AT TREATED PLOTS
# Filter treated plots
treated <- filter(topmems, TreatCat != "N")
# 79 treated plots
treated.high <- filter(high.mems, TreatCat != "N")
# 53 of the treated plots have high membership values (26 do not; 33%)
# How many treated plots in each cluster?
table(high.mems$Cluster)
table(treated.high$Cluster)
# Treatment plot
treated <- mutate(treated, TreatName = ifelse(TreatCat == "C", "Chemical",
                                              ifelse(TreatCat == "F", "Fire",
                                                     ifelse(TreatCat == "M", "Mechanical", "Mechanical/Seeded"))))


ggplot(treated, aes(fill = as.factor(Cluster), x = TreatCat, y = as.factor(Cluster))) + geom_bar(position = "fill", stat = "identity") +
  scale_fill_manual(values = c("olivedrab3", "cyan",  "greenyellow", "royalblue4", "green3", "royalblue2",
                               "peru", "aquamarine3", "magenta2", "yellow3", "gray48", "black", "yellow" )) + 
  labs(title = "Vegetation clusters within treatments", x = "Treatment Type", y = "Proportion of Treatment", fill = "Vegetation Cluster") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16),  
        axis.title.x = element_text(face = "bold"), axis.title.y = element_text(face = "bold"),
        legend.title = element_text(size = 10, face = "bold"), legend.text = element_text(size = 10))






###### LOOK AT INDICATOR SPECIES WITHIN CLUSTERS
indval <- indval(fg.foliar, topmems$Cluster)
summary(indval)



# Ordination plots of highmems, treatments, etc. as factors
library(BiodiversityR)

oplot <- ordiplot(vegPCA, type = "none")
ordisymbol(oplot, analysis.table, factor = "TreatCat", legend.x = "topright", rainbow.colors = TRUE, cex = 0.9, bg = "gray")
ordispider(vegPCA, veg.fanny$clustering, col = "gray", label = T)
oplot <- ordiplot(vegPCA, type = "none")
analysis.table$MLRA <- as.factor(analysis.table$MLRA)
oplot <- ordiplot(vegPCA, type = "none")
ordisymbol(oplot, analysis.table, factor = "MLRA", legend.x = "topright", rainbow.colors = TRUE, cex = 0.9, bg = "gray")
ordispider(vegPCA, veg.fanny$clustering, col = "gray", label = T)



# FSO
library(fso)
elev.fso <- fso(analysis.table$Elevation, fg.foliar.dist, permute = 1000)
plot(elev.fso, xlab = "Elevation", ylab = "Apparent Elevation")
fso <- fso(analysis.table$HZUpperMaxEff, fg.foliar.dist)
plot(fso, xlab = "Value", ylab = "Apparent")

vars.fso <- fso(~ analysis.table$Elevation + analysis.table$AvgPrecip + analysis.table$Slope + analysis.table$TempMin +
                  analysis.table$Depth +
                  analysis.table$MaxEff + analysis.table$HZUpperMaxEff, fg.foliar.dist)
summary(vars.fso)




