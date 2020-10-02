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
analysis.table <- select(analysis.table, -X)

analysis.table <- left_join(analysis.table, soildata.newvars)

analysis.table <- na.omit(analysis.table)


# Remove plots with highly indicative speices: black sagebrush, ponderosa, doug fir
obv.species.subset <- filter(analysis.table, Pseudotsuga > 0 | Pinus.ponderosa > 0 | Abies > 0)

analysis.table <- subset(analysis.table, !(analysis.table$PrimaryKey %in% obv.species.subset$PrimaryKey))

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
# Woody plants over 100: frigida, nova, tridentata, chrysothamnus, ericameria, gutierrezia, mono and scop, winterfat,
# pied, so chrysothamnus is hte only one that would need justification (for not being species specific)
# With soil is saved as dataframe
# write.csv(fg.foliar, "fg.foliar.gen.s.csv")
fg.foliar.dist <- vegdist(fg.foliar, method = "bray", binary = FALSE)

names(analysis.table)


env <- dplyr::select(analysis.table, Elevation, Slope, AvgPrecip, Depth, Clay15, Clay30, Frags0,
                     Eff15, PH_30cm)
                    
# PCoA on functional groups
vegPCA <- cmdscale(fg.foliar.dist, k = 2, eig = TRUE)
vegPCA$GOF
vegPCA <- cmdscale(fg.foliar.dist)
ordiplot(vegPCA, type = "text")
fit <- envfit(vegPCA, fg.foliar, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
fit
plot(fit, p.max = 0.05, col = "red")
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
veg.fanny <- fanny(fg.foliar.dist, k = 16, memb.exp = 1.2, maxit = 1000)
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
analysis.table <- mutate(analysis.table, ID = rownames(analysis.table))
analysis.table$ID <- as.numeric(analysis.table$ID)
topmems<- inner_join(topmems, analysis.table)

# QC, make sure id's linked properly between topmems and analysis.table
temp <- topmems %>%
  filter(Cluster == "V7") %>%
  select(ID:PrimaryKey, Pinus.edulis) 
temp <- filter(topmems, Pinus.edulis > 10)
# Revise cluster number
# Turn back into factors with V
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


high.mems <- filter(topmems, MemVal > 0.5)
low.mems <- filter(topmems, MemVal < 0.5)
write.csv(high.mems, "highmems.gen.noobvs.csv")
write.csv(low.mems, "lowmems.gen.csv")
# 139 are high (65%)
# 74 low (35%)


# Summaries of species
# Look at summary statistics for each cluster
names(high.mems)
table(high.mems$Cluster)
high.mem.sums <- high.mems %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster) %>%
  gather(Species, MeanCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(mean))

high.mems.min <- high.mems %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster) %>%
  gather(Species, MinCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(min))

high.mems.max <- high.mems %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster) %>%
  gather(Species, MaxCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(max))


# Lowmems species into long format
names(low.mems)
low.mems <- select(low.mems, ID:OldCluster, Cluster, MemVal:SS_T)
low.long <- select(low.mems, PrimaryKey, PlotID, Cluster, MemVal, AvgPrecip, Slope, Elevation, 
                   MaxEff, HZUpperMaxEff, Depth, R, S, Gap2, TreatType:TreatCat, Clay_5cm:Yucca)
low.long <- gather(low.long, Type, Cover, AvgPrecip:Yucca, factor_key = FALSE)
write.csv(low.long, "low.long.csv")
# Low sprich
lows <- select(low.mems, PrimaryKey, PlotID)
low.sprich <- subset(sprich.wide, sprich.wide$PrimaryKey %in% lows$PrimaryKey)
low.sprich <- gather(low.sprich, Species, Count, Abies:Yucca)
low.sprich <- filter(low.sprich, Count > 0)
low.sprich <- left_join(low.sprich, lows)
write.csv(low.sprich, "low.sprich.csv")
# Calculate frequency with species richness
names(topmems)
topmems.sprich <- select(topmems, PrimaryKey, Cluster)
topmems.sprich <- topmems.sprich %>%
  left_join(sprich.wide)

highmems.sprich.count <- topmems.sprich %>%
  subset(topmems.sprich$PrimaryKey %in% high.mems$PrimaryKey)
  
table(high.mems$Cluster)
names(highmems.sprich.count)

highmems.sprich.count <- highmems.sprich.count %>%
  dplyr::select(Cluster, Abies:Yucca) %>%
  gather(Species, Count, Abies:Yucca) %>%
  filter(Count > 0) %>%
  select(-Count) %>%
  group_by(Cluster, Species) %>%
  summarize(Count = n()) %>%
  mutate(Frequency = ifelse(Cluster == 1 | Cluster == 13 | Cluster == 15 | Cluster == 16, (Count*100)/5,
                            ifelse(Cluster == 2 | Cluster == 3, (Count*100)/11,
                                   ifelse(Cluster == 4 | Cluster == 8 | Cluster == 14, (Count*100)/9,
                                          ifelse(Cluster == 5, (Count*100)/15,
                                                 ifelse(Cluster == 6, (Count*100)/15,
                                                                       ifelse(Cluster == 7 | Cluster == 10, (Count*100)/10,
                                                                              ifelse(Cluster == 9, (Count*100)/6,
                                                                                     ifelse(Cluster == 11, (Count*100)/8, (Count*100)/7)))))))))
                                                              
highmems.sprich.count <- select(highmems.sprich.count, -Count)
# Join summary tables
high.mem.sums <- high.mem.sums %>%
  inner_join(high.mems.min) %>%
  inner_join(high.mems.max) %>%
  filter(MeanCover > 0 | MinCover > 0 | MaxCover > 0)
write.csv(high.mem.sums, "high.mem.nomixedcon.sums.csv")

# Test soil range
temp2 <- high.mem.sums %>%
  filter(Species == "S") %>%
  mutate(Range = MaxCover - MinCover)

high.mems.sprich.sums <- high.mem.sums %>%
  inner_join(highmems.sprich.count) 
write.csv(high.mems.sprich.sums, "high.mems.sprich.sums.csv")
write.csv(highmems.sprich.count, "highmems.sprich.count.csv")
# Make structure table

# Summarize by broad functional groups
fgroup.codes.broad <- read.csv("fgroup.codes.broad.csv")
fgroup.codes.genera <- read.csv("fgroup.codes.genera.csv")
fgroup.codes.broad <- rename(fgroup.codes.broad, Species = SpeciesCode)
fgroup.codes.broad <- left_join(fgroup.codes.genera, fgroup.codes.broad)
fgroup.codes.broad <- fgroup.codes.broad %>%
  select(-Species) %>%
  rename(Species = Group)
highmem.sums.broad <- high.mem.sums %>%
  left_join(fgroup.codes.broad) 
highmem.sums.broad <- highmem.sums.broad %>%
  distinct() %>%
  na.omit() %>%
  select(-Species, -MinCover, -MaxCover) %>%
  group_by(Cluster, CoarseGroup) %>%
  summarise(MeanSum = sum(MeanCover))
write.csv(highmem.sums.broad, "highmem.sums.broad.csv")
# Updated frequencies for functional groups from SPRICH
highmem.frequpdate <- select(high.mem.sums, Cluster, Species, MeanCover)
highmem.frequpdate <- left_join(highmem.frequpdate, highmems.sprich.count)
write.csv(highmem.frequpdate, "highmem.frequpdate.csv")


# Save highmem table as categorical for JMP
high.mems.jmp <- mutate(high.mems, ClusterCat = ifelse(Cluster == 1, "V1",
                                                       ifelse(Cluster == 2, "V2",
                                                              ifelse(Cluster == 3, "V3",
                                                                     ifelse(Cluster == 4, "V4",
                                                                            ifelse(Cluster == 5, "V5",
                                                                                   ifelse(Cluster == 6, "V6",
                                                                                          ifelse(Cluster == 7, 'V7',
                                                                                                 ifelse(Cluster == 8, "V8",
                                                                                                        ifelse(Cluster == 9, "V9",
                                                                                                               ifelse(Cluster == 10, "V10",
                                                                                                                      ifelse(Cluster == 11, "V11",
                                                                                                                             ifelse(Cluster == 12, "V12",
                                                                                                                                    ifelse(Cluster == 13, "V13",
                                                                                                                                           ifelse(Cluster == 14, "V14",
                                                                                                                                                  ifelse(Cluster == 15, "V15", "V16"))))))))))))))))











write.csv(high.mems.jmp, "high.mems.jmp.csv")


# Summarize abiotics for highmems
highmems.abiotics <- high.mems %>%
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
            MaxR = max(R),
            MinSurfFrag = min(SurfaceFrags),
            MaxSurfFrag = max(SurfaceFrags),
            MinOC = min(OC_5cm),
            MaxOC = max(OC_5cm),
            MinPH = min(PH30div),
            MaxPH = max(PH30div),
            MinClay = min(Clay_30cm),
            MaxClay = max(Clay_30cm),
            MinSand = min(Sand_0cm),
            MaxSand = max(Sand_0cm))


soil.data.table <- read.csv("soil.data.table.csv")
soil.data.table <- select(soil.data.table, -X)
# Subset by clusters
high12 <- filter(high.mems, Cluster == 12)
soils12 <- subset(soil.data.table, soil.data.table$PrimaryKey %in% high12$PrimaryKey)

temp <- filter(high.mems, PlotID == "Gravelly Loam - 54" | PlotID == "Gravelly Loam - 53")




# Filter treated plots
treated <- filter(topmems, TreatCat != "N")
# 78 treated plots
treated.high <- filter(high.mems, TreatCat != "N")
# 50 of the treated plots have high membership values (28 do not; 36%)
table(treated.high$Cluster)
table(treated$Cluster)
table(high.mems$Cluster)
table(topmems$Cluster)


write.csv(treated, "treated.csv")
names(treated)
treated <- select(treated, PrimaryKey, Cluster, PlotID, AvgPrecip, Slope, Elevation, Slope_Shape, SurfaceFrags, HZUpperMaxEff, MaxEff,
                  Depth, EffChange, TPI, Northness, Eastness, PDIR, KSat_surf, TreatType, TimeSince, TreatCat, Clay_15cm, Clay_30cm,
                  Sand_5cm, Sand_15cm, Sand_30cm, PH_5cm:PH_60cm, BD_5cm:BD_60cm, OC_5cm:OC_30cm, Abies:Yucca, Gap2, L, TL, WL, S, SS_T, SS_NC, SS_C)
unique(treated$TreatCat)
M <- filter(treated, TreatCat == "M")
write.csv(M, "M.csv")
MS <- filter(treated, TreatCat == "MS")
table(MS$Cluster)
write.csv(MS, "MS.csv")
C <- filter(treated.high, TreatCat == "C")
write.csv(C, "C.csv")

# Ordination of treatments
names(treated)
unique(treated$Cluster)
treat.dist <- select(treated, AvgPrecip:Elevation, SurfaceFrags:KSat_surf, Clay_15cm, Clay_30cm, Sand_5cm, Sand_15cm, Sand_30cm,
                     PH_5cm, PH_15cm, PH_30cm, BD_5cm, OC_5cm)
treat.dist.gower <- daisy(treat.dist, metric = "gower")
treatPCA <- cmdscale(treat.dist.gower)
ordiplot(treatPCA)
fit <- envfit(treatPCA, treat.dist, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
fit
plot(fit, p.max = 0.05, col = "black")
# Display clusters as colors
plot(treatPCA, type = "n")
points(treatPCA, display = "sites", pch = c(15, 16, 17, 18)[as.factor(treated$TreatCat)], col = colors[as.factor(treated$Cluster)])
ordispider(treatPCA, treated$Cluster, col = "gray", label = T)
ordihull(treatPCA, treated$Cluster, draw = "polygon", col = colors, label = TRUE)
fit <- envfit(treatPCA, treat.dist, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
fit
plot(fit)
# Plot treated plots within all
topmems <- mutate(topmems, Treated = ifelse(TreatCat == "N", "N", "Y"))
plot(vegPCA, type = "n")
points(vegPCA, display = "sites", col = colors[as.factor(topmems$Treated)], pch = c(0, 17)[as.factor(topmems$Treated)])
ordispider(vegPCA, topmems$Cluster, col = "gray", label = T)






# Environmental ordination
env <- dplyr::select(analysis.table, Elevation, Slope, AvgPrecip, PH_30cm, OC_5cm,
            Depth, MaxEff, R)
env.dist <- daisy(env, metric = "gower")
envPCA <- cmdscale(env.dist)
ordiplot(envPCA, type = "t")
ordiplot(envPCA, dis = "si", type = "n", main = "Vegetation Clusters in Abiotic Ordination Space")
stars(veg.fanny$membership, locatio = envPCA, draw.segm = TRUE, add = TRUE, scale = FALSE, len = 0.08, col.segments = colors)
ordispider(envPCA, veg.fanny$clustering, col = "gray", label = T)
# Vectorize
fit <- envfit(envPCA, env, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
plot(fit, p.max = 0.05, col = "black")
fit

# Indicator species
library(indicspecies)
spgroups <- topmems$Cluster
spgroups

indval <- multipatt(fg.foliar, spgroups, control = how(nperm=999))
summary(indval)
# Outbig too big to compute? Generates error...
# Try with labdsv
library(labdsv)
indval <- indval(fg.foliar, topmems$Cluster)
summary(indval)
# Or (code from blog)
gr <- indval$maxcls[indval$pval<=0.05]
iv <- indval$indcls[indval$pval<=0.05]
pv <- indval$pval[indval$pval<=0.05]
fr <- apply(fg.foliar>0, 2, sum)[indval$pval<=0.05]
indvalsummary <- data.frame(group=gr, indval=iv, pvalue=pv, freq=fr)
indvalsummary <- indvalsummary[order(indvalsummary$group, -indvalsummary$indval),]
indvalsummary
# Try indicator species analysis with presence/absence species richness
sprich.wide.subset <- subset(sprich.wide, sprich.wide$PrimaryKey %in% high.mems$PrimaryKey)
spgroups <- high.mems$Cluster
spgroups
sprich.pa <- select(sprich.wide.subset, -PrimaryKey)
# Remote species with no presence
colSums(sprich.pa)
sprich.pa <- select(sprich.pa, -Abies, -Almutaster, -Artemisia.bigelovii, -Artemisia.filifolia,
                    -Brickellia, -Bromus.b, -Chaenactis, -Cholla, -Cryptantha, -Dalea, -Ephedra, -Erysimum,
                    -Escobaria, -Fallugia, -Helianthella, -Heliomeris, -Iris, -Lactuca, -Lesquerella,
                    -Lycium, -Mertensia, -Pediocactus, -Platyschkuhria, -Rosa, -Sarcobatus, -Senecio, -Solidago,
                    -Stephanomeria, -Tradescantia, -Verbena)
indval <- indval(sprich.pa, high.mems$Cluster)
summary(indval)
gr <- indval$maxcls[indval$pval<=0.05]
iv <- indval$indcls[indval$pval<=0.05]
pv <- indval$pval[indval$pval<=0.05]
fr <- apply(fg.foliar>0, 2, sum)[indval$pval<=0.05]
indvalsummary <- data.frame(group=gr, indval=iv, pvalue=pv, freq=fr)
indvalsummary <- indvalsummary[order(indvalsummary$group, -indvalsummary$indval),]
indvalsummary
# Other package
spgroups <- high.mems$Cluster
spgroups
indval <- multipatt(sprich.pa, spgroups, control = how(nperm=999))
summary(indval)

# Treatstack
treated <- filter(high.mems, TreatCat != "N")
Chem <- filter(high.mems, TreatCat == "C")
treated <- mutate(treated, TreatName = ifelse(TreatCat == "C", "Chemical",
                                        ifelse(TreatCat == "F", "Fire",
                                               ifelse(TreatCat == "M", "Mechanical", "Mechanical/Seeded"))))
treated <- mutate(treated, ClustName = ifelse(ClusterNum == 4.3, "4.3: Western wheat/bare soil",
                                        ifelse(ClusterNum == 6.3, "6.3: Blue grama/large gaps",
                                               ifelse(ClusterNum == 1.3, "1.3: Big sagebrush/bare soil",
                                                      ifelse(ClusterNum == 6.4, "6.4: Snakeweed/bare soil",
                                                             ifelse(ClusterNum == 4.2, "4.2: Western wheat/big sagebrush",
                                                                    ifelse(ClusterNum == 3.2, "3.2: Mixed forest",
                                                                           ifelse(ClusterNum == 6.2, "6.2: Blue grama/snakeweed",
                                                                                  ifelse(ClusterNum == 3.1, "3.1: Pinon forest",
                                                                                         ifelse(ClusterNum == 4.1, "4.1: Western wheat",
                                                                                                ifelse(ClusterNum == 4.4, "4.4: Western wheat/large gaps", "6.1: Blue grama")))))))))))

ggplot(treated, aes(fill = as.factor(ClustName), x = TreatName, y = ClusterNum)) + geom_bar(position = "fill", stat = "identity") +
  scale_fill_manual(values = c("olivedrab3", "cyan",  "greenyellow", "royalblue4", "green3", "royalblue2",
                               "peru", "aquamarine3", "magenta2", "yellow3", "gray48" )) + 
  labs(title = "Vegetation clusters within treatments", x = "Treatment Type", y = "Proportion of Treatment", fill = "Vegetation Cluster") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16),  
        axis.title.x = element_text(face = "bold"), axis.title.y = element_text(face = "bold"),
        legend.title = element_text(size = 10, face = "bold"), legend.text = element_text(size = 10))

colors


shal <- filter(high.mems, Depth < 50)

deep <- filter(high.mems, Depth > 65 & AvgPrecip > 322 & Clay_30cm > 26)

# R Part on treatments
names(high.mems)
temp <- filter(high.mems, TreatCat == "MS")
write.csv(temp, "MS.csv")
envvars <- select(temp,PDIR, SurfaceFrags, MaxEff, HZUpperMaxEff, EffChange, Depth, TPI,
                  Northness:Eastness, KSat_surf, TimeSince, Clay_15cm, Clay_30cm, PH_30cm, Cluster)
envtree <- rpart(Cluster ~ ., data = envvars, method = "class", minsplit = 2)
rpart.plot(envtree, type = 2, extra = 2, under = TRUE, box.palette = "auto")
rpart.rules(envtree)
# High misclassification











# Ordiplot of highmems, treats, etc. as factors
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

vars.fso <- fso(~analysis.table$Elevation + analysis.table$AvgPrecip + analysis.table$Slope + analysis.table$TempMin +
                analysis.table$BD_5cm + analysis.table$PH_30cm + analysis.table$OC_5cm + analysis.table$Depth +
                analysis.table$MaxEff + analysis.table$HZUpperMaxEff, fg.foliar.dist)
summary(vars.fso)
plot(vars.fso, "analysis.table.Elevation")

vars.mfso <- mfso(~analysis.table$Elevation + analysis.table$AvgPrecip + analysis.table$Slope + analysis.table$TempMin +
                    analysis.table$BD_5cm + analysis.table$PH_30cm + analysis.table$OC_5cm + analysis.table$Depth +
                    analysis.table$MaxEff + analysis.table$HZUpperMaxEff, fg.foliar.dist, permute = 1000)
summary(vars.mfso)
plot(vars.mfso)
plot(vars.mfso, dis = fg.foliar.dist)

# This makes it looks as if much more total variation in explained than by a traditional ordination (PCOA)



# Some analysis by regions
soils.data <- read.csv("soil.data.table.csv")
region1 <- filter(high.mems, Longitude < -105.9280862)
r1soils <- subset(soils.data, soils.data$PrimaryKey %in% region1$PrimaryKey)
r1soils <- inner_join(r1soils, region1)
r1.12 <- filter(r1soils, Cluster == 12)
r1.1 <- filter(r1soils, Cluster == 1)
r1.treat <- filter(r1soils, TreatCat != "N")
temp <- filter(r1soils, PercentClay > 22)

# Join for all highmems
high.mems.soils <- subset(soils.data, soils.data$PrimaryKey %in% high.mems$PrimaryKey)
high.mems.soils <- select(high.mems.soils, -X)
high.mems.soils <- select(high.mems.soils, PrimaryKey, Texture, PercentClay, SandEst, TotalFragments, 
                          HorizonNumber)
high.mems.soils$HorizonN2 <- high.mems.soils$HorizonNumber
high.mems.soils$HorizonN3 <- high.mems.soils$HorizonNumber
high.mems.soils$HorizonN4 <- high.mems.soils$HorizonNumber
names(high.mems.soils)
high.mems.soils$Text <- "Text"
high.mems.soils$Clay <- "Clay"
high.mems.soils$Sand <- "Sand"
high.mems.soils$Frags <- "Frags"
high.mems.soils <- select(high.mems.soils, PrimaryKey:TotalFragments, HorizonNumber, Text,
                          HorizonN2, Clay, HorizonN3, Sand, HorizonN4, Frags)
high.mems.soils <- high.mems.soils %>%
  unite(TextH, HorizonNumber:Text, sep = ".", remove = TRUE) %>%
  unite(ClayH, HorizonN2:Clay, sep = ".", remove = TRUE) %>%
  unite(SandH, HorizonN3:Sand, sep = ".", remove = TRUE) %>%
  unite(FragsH, HorizonN4:Frags, sep = ".", remove = TRUE)
names(high.mems.soils)
high.mems.soils <- high.mems.soils %>%
  group_by(PrimaryKey) %>%
  spread(TextH, Texture) %>%
  spread(ClayH, PercentClay) %>%
  spread(SandH, SandEst) %>%
  spread(FragsH, TotalFragments) 

high.mems.soils.notext <- high.mems.soils %>%
  select(1, 8:25)
high.mems.soils.notext <- high.mems.soils.notext %>%
  group_by(PrimaryKey) %>%
  summarise_all(sum)





# Join high and low mem tables; subset plots to clusters and concepts
lowmems.assign <- read.csv("lowmems.assign.csv")
names(lowmems.assign)
lowmems.assign <- filter(lowmems.assign, Final.Cluster != "Multisite")
lowmems.assign <- select(lowmems.assign, PrimaryKey, Site = Ecological.Site.Concept, Cluster = Final.Cluster)
lowmems.assign$V <- "V"
lowmems.assign <- select(lowmems.assign, PrimaryKey, V, Site, Cluster)
lowmems.assign <- unite(lowmems.assign, Final, V:Cluster, sep = ".")


  

# Separate columns  
all.assigned.sep <- all.assigned %>%
  separate(Final, into = c("Site", "Cluster"), sep  = ".")
  
  
  
# Add abiotic vars for CART
names(analysis.table)
abiotics.all <- select(analysis.table, PrimaryKey, Elevation, AvgPrecip, Slope, Depth, PH_30cm, Sand_5cm, Sand_15cm, 
                       Clay_15cm, Clay_30cm, SurfaceFrags, TreatType, TimeSince, PDIR, HZUpperMaxEff, SurfacePctClay, 
                       MaxFrags, Slope_Shape)
all.assigned <- left_join(all.assigned, abiotics.all)
write.csv(all.assigned, "all.assigned.csv")

unique(all.assigned$Final)
table(all.assigned$Final)

all.summary <- all.assigned %>%
  group_by(Final) %>%
  summarize(count = n())


analysis.table.assigned <- left_join(analysis.table.assigned, pscs)
write.csv(analysis.table.assigned, "analysis.table.assigned.992020.csv")


# Prepare original assigned analysis table for CART in JMP
# Going to remove mixed conifer
# Read in
analysis.table.assigned <- read.csv("analysis.table.assigned.csv")
analysis.table.assigned <- select(analysis.table.assigned, -X)
# Round some variables: precip, elevation, slope
analysis.table.assigned$Elevation <- round(analysis.table.assigned$Elevation, digits = 0)
analysis.table.assigned$AvgPrecip <- round(analysis.table.assigned$AvgPrecip, digits = 0)
analysis.table.assigned$Slope <- round(analysis.table.assigned$Slope, digits = 0)
analysis.table.assigned$Depth <- round(analysis.table.assigned$Depth, digits = 0)
# Join with new soil vars
soildata.newvars <- read.csv("soil.data.newvars.csv")
soildata.newvars <- select(soildata.newvars, -X)
analysis.table.assigned <- left_join(analysis.table.assigned, soildata.newvars)
# Filter out rock outcrop sites, and quercus/graminoid
analysis.table.assigned <- filter(analysis.table.assigned, Cluster != "18" & Cluster != "17" & Cluster != "Multisite")

write.csv(analysis.table.assigned, "assigned.92420.csv")

# Add PSCs
assigned.92420 <- read.csv("assigned.92420.csv")
assigned.92420 <- left_join(assigned.92420, pscs)
write.csv(assigned.92420, "assigned.92420.csv")

pscs <- select(particle.size.calc, PrimaryKey, PSC)
analysis.table.assigned <- left_join(analysis.table.assigned, pscs)

# Round ph
assigned.92420$PH_30cm <- assigned.92420$PH_30cm/10
assigned.92420$PH_30cm <- round(assigned.92420$PH_30cm/0.5)*0.5

analysis.table.assigned <- mutate(analysis.table.assigned, PH_30R = PH_30cm/10)
analysis.table.assigned$PH_30R <- round(analysis.table.assigned$PH_30R/0.5)*0.5


write.csv(analysis.table.assigned, "analysis.table.assigned.csv")


# Simplified clusters?
# Combine invaded states (11/15)
# Combine 10 and 14
# Combine grass states (13 and 8)

assigned.92420 <- mutate(assigned.92420, ClusterComb = ifelse(Cluster == 1, "Sagebrush/C4",
                                                              ifelse(Cluster == 2, "Sagebrush/Trees",
                                                                     ifelse(Cluster == 3, "Sagebrush/Soil",
                                                                            ifelse(Cluster == 4, "Winterfat/C4",
                                                                                   ifelse(Cluster == 5, "Winterfat/Soil",
                                                                                          ifelse(Cluster == 6 | Cluster == 7, "Forest",
                                                                                                 ifelse(Cluster == 8 | Cluster == 13, "Perennial Grassland",
                                                                                                        ifelse(Cluster == 9, "WW/Sagebrush",
                                                                                                               ifelse(Cluster == 10 | Cluster == 14 | Cluster == 16, "Perennial Grass/Snakeweed",
                                                                                                                      ifelse(Cluster == 12, "Black Sage/Grass",
                                                                                                                             ifelse(Cluster == 15 | Cluster == 11, "Invaded",
                                                                                                                                    ifelse(Cluster == 20, "Black Sage/Soil",
                                                                                                                                           ifelse(Cluster == 21, "Post-fire", "NA"))))))))))))))
table(assigned.92420$ClusterComb)
