# Whole area fuzzies


# From BIOENV in other script (with genus/trait groups)
# Correlation of 0.511 with Elevation, Slope, AvgPrecip, Depth, PH_30cm, BD_5cm, KSat_surf, OC_5cm (soil not included in dissimilarity matrix)
# When S is included in dissimilarity matrix, correlation is lower (0.24) and there are 5 parameters: Elevation, AvgPrecip, MaxEff, PH_30cm, KSat_surf
# Why would fuzzy clustering produce higher membership values (less fuzziness) with same paramters but lower bioenv corr when soils are included?



setwd("C:\\Users\\aheller\\Desktop\\ESDs\\Analysis\\esd-dev\\Working Tables")
# 
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Working Tables")


library(tidyverse)
library(vegan)
library(cluster)

# Note from 1/31/20: abiotics more predictive it seems (in partition) when S not included...
# Note from 2/3/2020: use high.mem.gen tables to keep building STMs in working storyboard


# Read in full species analysis table, subset to monument, with treats, indicators, etc. attached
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
# With soil is saved as dataframe
# write.csv(fg.foliar, "fg.foliar.gen.s.csv")
fg.foliar.dist <- vegdist(fg.foliar, method = "bray", binary = FALSE)

names(analysis.table)
env <- dplyr::select(analysis.table, Elevation, Slope, AvgPrecip, Depth, PH_30cm, BD_5cm, KSat_surf, OC_5cm, Depth)
                    
# PCoA on functional groups
vegPCA <- cmdscale(fg.foliar.dist)
ordiplot(vegPCA, type = "text")
fit <- envfit(vegPCA, fg.foliar, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
fit
plot(fit, p.max = 0.05, col = "red")
fit <- envfit(vegPCA, env, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
fit
plot(fit, p.max = 0.05, col = "blue")



# Test indicator species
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
# Ordination
clusplot(veg.fanny, lines = 0, labels = 3, plotchar = FALSE, col.text = "black", cex.text = 0.9)


# Or, with ordiplot
colors <- c("darkseagreen4", "khaki2", "royalblue1", "darkseagreen1", "lightskyblue", "khaki3", "sienna3", "royalblue3", "snow4", "sienna4",
            "khaki4", "darkseagreen3", "khaki1", "plum3", "royalblue4", "plum4")
# Plot colors
plot(1:16, 1:16, col= colors, pch= 19, cex=3, xlab="", ylab="")
axis(1, seq(0,16,1))
# Ordinate
ordiplot(vegPCA, main = "Fuzzy Clusters - Plant Abundance")
stars(veg.fanny$membership, locatio = vegPCA, draw.segm = TRUE, add = TRUE, scale = FALSE, len = 0.12, 
      col.segments = colors)
ordispider(vegPCA, veg.fanny$clustering, col = "gray", label = T)
# Just plot "driving" groups
names(fg.foliar)
plantselect <- dplyr::select(fg.foliar, Pinus.edulis, Juniperus.monosperma, Juniperus.scopulorum,  Artemisia.tridentata, 
                      Rhizomatous.Elymus = Elymus.R, Bunch.Bouteloua = Bouteloua.B, Kraschenninikovia.lanata = Kraschenninikovia., Bare.soil = S, 
                      Large.gaps = Gap2, Artemisia.frigida, Cercocarpus, Gutierrezia, Bunch.Koeleria = Koeleria.B, 
                      Bunch.Muhlenbergia = Muhlenbergia.B, Opuntia, Symphoricarpos, Yucca)
fit <- envfit(vegPCA, plantselect, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
plot(fit, p.max = 0.05, col = "black", cex = 1.5)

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


high.mems <- filter(topmems, MemVal > 0.5)
low.mems <- filter(topmems, MemVal < 0.5)
# 161 are high (76%)
# 52 low (24%)
















write.csv(high.mems, "highmems.gen.csv")
# Look at soil characteristics within clusters
# Plot
#colors <- c("brown3", "green3", "royalblue2", "peru", "aquamarine3", "magenta2", "yellow3", "gray48", 
# "purple4", "olivedrab3",
# "cyan", "deeppink3", "greenyellow", "palevioletred1", "royalblue4", "black")
library(ggplot2)
unique(topmems$Cluster)
topmems %>%
  filter(Cluster == "V3" | Cluster == "V10" | Cluster == "V11") %>%
  ggplot(aes(x = Cluster, y = PH_30cm, fill = Cluster)) +
  geom_boxplot(fill = c("olivedrab3", "cyan", "royalblue2"), 
               color = c("olivedrab3", "cyan", "royalblue2")) +
  geom_jitter(color = "black", size= 1, alpha=0.9) 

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






# Plot
env <- dplyr::select(analysis.table, Elevation, Slope, AvgPrecip, PH_30cm, OC_5cm,
            Depth, KSat_surf)
env.dist <- daisy(env, metric = "gower")
envPCA <- cmdscale(env.dist)
ordiplot(envPCA, type = "t")
ordiplot(envPCA, dis = "si", type = "n", main = "Vegetation Clusters in Abiotic Ordination Space")
stars(veg.fanny$membership, locatio = envPCA, draw.segm = TRUE, add = TRUE, scale = FALSE, len = 0.05, col.segments = colors)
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

# Should recalculate frequency with species richness instead
table(high.mems$Cluster)
high.mems.count <- high.mems %>%
  select(Cluster, Abies:Yucca) %>%
  gather(Species, Mean, Abies:Yucca) %>%
  filter(Mean > 0) %>%
  select(-Mean) %>%
  group_by(Cluster, Species) %>%
  summarise(Count = n()) %>%
  mutate(Frequency = ifelse(Cluster == "V1" | Cluster == "V15" | Cluster == "V3" | Cluster == "V5", (Count*100)/5,
                            ifelse(Cluster == "V10", (Count*100)/15,
                                   ifelse(Cluster == "V11" | Cluster == "V16" | Cluster == "V8", (Count*100)/9,
                                          ifelse(Cluster == "V12" | Cluster == "V4", (Count*100)/11,
                                                 ifelse(Cluster == "V13", (Count*100)/8,
                                                        ifelse(Cluster == "V14", (Count*100)/14,
                                                               ifelse(Cluster == "V2" | Cluster == "V7", (Count*100)/10,
                                                                      ifelse(Cluster == "V6", (Count*100)/6, (Count*100)/7)))))))))

table(high.mems$Cluster)

high.mem.sums <- high.mem.sums %>%
  inner_join(high.mems.min) %>%
  inner_join(high.mems.max) %>%
  inner_join(high.mems.count) %>%
  filter(MeanCover > 0 | MinCover > 0 | MaxCover > 0)
high.mem.sums <- dplyr::select(high.mem.sums, -Count)

write.csv(high.mem.sums, "high.mem.sums.gen.csv")



# Boxplots of soil variables across clusters
# Change cluster names
high.mems <- mutate(high.mems, ClusterNum = ifelse(Cluster == "V1", 1,
                                                   ifelse(Cluster == "V2", 2,
                                                          ifelse(Cluster == "V3", 3,
                                                                 ifelse(Cluster == "V4", 4,
                                                                        ifelse(Cluster == "V5", 5,
                                                                               ifelse(Cluster == "V6", 6,
                                                                                      ifelse(Cluster == "V7", 7,
                                                                                             ifelse(Cluster == "V8", 8,
                                                                                                    ifelse(Cluster == "V9", 9,
                                                                                                           ifelse(Cluster == "V10", 10, 
                                                                                                                  ifelse(Cluster == "V11", 11,
                                                                                                                         ifelse(Cluster == "V12", 12,
                                                                                                                                ifelse(Cluster == "V13", 13,
                                                                                                                                       ifelse(Cluster == "V14", 14,
                                                                                                                                              ifelse(Cluster == "V15", 15, 16))))))))))))))))
                                                                                 
names(high.mems)  

ggplot(high.mems, aes(x = as.factor(ClusterNum), y = Elevation, color = as.factor(ClusterNum)))+ 
  geom_boxplot(color = "black",
               fill = as.factor(colors)) + geom_jitter(color = "black") + labs(title = "Elevation across clusters", 
                                                                               x = "Cluster Number", y = "Elevation (m)") +
  theme(plot.title = element_text(hjust = 0.5))



high.mems %>%
  filter(TreatCat != "N") %>%
  ggplot(aes(x = as.factor(ClusterNum), y = TimeSince)) + 
           geom_boxplot(color = "black") + geom_jitter(color = "black")


ggplot(high.mems, aes(x = as.factor(ClusterNum), y = AvgPrecip, color = as.factor(Type)))+ 
  geom_boxplot(color = c("#69b3a2", "grey"),
               fill = as.factor(colors)) + labs(title = "Average annual precipitation across clusters", 
                                                                               x = "Cluster Number", y = "Average annual precipitation (mm)") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16),  axis.title.x = element_text(face = "bold"), axis.title.y = element_text(face = "bold"))


high.mems %>%
  mutate(ph30true = PH_30cm/10) %>%
  mutate(Type = ifelse(ClusterNum == 9, "Highlighted", "Normal")) %>%
  ggplot(aes(x = as.factor(ClusterNum), y= BD_5cm, fill = Type, alpha = Type)) + 
  geom_boxplot() +
  scale_fill_manual(values=c("purple4", "grey")) +
  scale_alpha_manual(values=c(1,0.1)) +
  theme(legend.position = "none") +
  labs(title = "Soil bulk density at 5 cm across clusters", 
      x = "Cluster Number", y = "Soil bulk density (kg / cubic-meter) at 5 cm") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16),  
        axis.title.x = element_text(face = "bold"), axis.title.y = element_text(face = "bold"))

# Scatterplot
plot(high.mems$PH_30cm, high.mems$HZUpperMaxEff)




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






# Cluster on environmental vars
names(env)
env <- dplyr::select(analysis.table, Elevation, Slope, AvgPrecip, PH_30cm, MaxEff, HZUpperMaxEff,
                     OC_5cm)
env.dist <- daisy(env, metric = "gower")
envPCA <- cmdscale(env.dist)
ordiplot(envPCA, type = "text")
ordiplot(envPCA, dis = "si", type = "n", main = "PCoA of Abiotic Variables")
stars(veg.fanny$membership, locatio = envPCA, draw.segm = TRUE, add = TRUE, scale = FALSE, len = 0.05, col.segments = colors)
legend("topright", legend = paste("Cluster", 1:16),
       col = colors, pt.bg = colors, bty = "n", pch = 21)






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



# Summarize species by cluster






temp <- filter(analysis.table, PlotID == "Malpais 119")
