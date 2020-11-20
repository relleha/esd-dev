# Code for visualizing assigned sites/clusters, treatments, etc.
# Also, testing for significant differences among sites and clusters
# Separated out of site_assign

# 11/6/20

# Setwd
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")
# Load packages
library(tidyverse)

# Read in data
sites.assigned.1030 <- read.csv("sites.assigned.1030.csv")
sites.assigned.1030 <- select(sites.assigned.1030, -X)
str(sites.assigned.1030$SiteGroup)

table(sites.assigned.1030$SiteGroup)

sites.assigned.1030$SiteGroup <- factor(sites.assigned.1030$SiteGroup, levels = c("1: Gorge Rim", "2: Mesic Alkaline Plains",
                                                                                "3: Frigid Alkaline Plains", "4: Fan Remnant",
                                                                                "5: Mesic Loamy Plains", "6: Frigid Loamy Plains",
                                                                                "7: Alluvial Fan", "8: Shallow Footslopes",
                                                                                "9: Deep Footslopes", "10: Volcanic Cones",
                                                                                "11: Rock Outcrop"))



# Plotting, testing


# Plot environmental variables across sites, boxplots
ggplot(sites.assigned.1030, aes(x = as.factor(SiteGroup), y = Elevation, fill = as.factor(SiteGroup))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("orangered3", "paleturquoise1", "paleturquoise4", "deepskyblue", "deepskyblue3",
                               "orchid4", "rosybrown", "palegreen1", "palegreen3", 
                               "palegreen4", "darkolivegreen")) +
  geom_point(alpha = 0.5) 



# PSCs by site
sites.pscs <- sites.assigned.107 %>%
  group_by(SiteName, PSC) %>%
  summarise(Count = n())

ggplot(sites.pscs, aes(fill = PSC, y = Count, x = SiteName)) +
  geom_bar(position = "stack", stat = 'identity')

# Clusters by site
sites.clusts <- sites.assigned.1030 %>%
  group_by(SiteGroup, Cluster) %>%
  summarise(Count = n())

ggplot(sites.clusts, aes(fill = as.factor(Cluster), y = Count, x = SiteGroup)) +
  geom_bar(position = "stack", stat = "identity") + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1", "goldenrod3", "gray", "darkorange1",
                               "black")) +
  theme(axis.text.x = element_text(angle = 90))



# Kruskal-wallis testing for significant differences
kruskal.test(Depth ~ MaxEff, data = sites.assigned.1030)
# Elevation is significant across many
# AvgPrecip is significant - there are distinct,intuitive groups
# Depth is significant - 9 from all except 7 - this test doesn't seem very good though?
# 9 and 11 form a group, significant with everyone else but not each other, otherwise few

# Pairwise comparison
pairwise.wilcox.test(sites.assigned.1030$MaxEff, sites.assigned.1030$SiteGroup)




# Plots
sites.assigned.1030 %>%
  ggplot(aes(x = as.factor(SiteGroup), y = Slope, fill = as.factor(SiteGroup))) +
  geom_boxplot() +
  scale_fill_manual(values = c("orangered3", "paleturquoise1", "paleturquoise4", "deepskyblue", "deepskyblue3",
                               "orchid4", "rosybrown", "palegreen1", "palegreen3", 
                               "palegreen4", "darkolivegreen", "gray")) +
  stat_compare_means()
# Make compact letters
library(ggpubr)

# Clusters
ggplot(sites.assigned.107, aes(x = as.factor(Cluster), y = S, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1", "chocolate1", "gray83", "firebrick1")) +
  geom_hline(yintercept = 20, linetype = 2) 




# Group clusters by dominant species
unique(sites.assigned.1030$Cluster)
sites.assigned.1030 <- sites.assigned.1030 %>%
  mutate(ClusterGroup = ifelse(Cluster == 1 | Cluster == 2 | Cluster == 3, "Sagebrush",
                               ifelse(Cluster == 4 | Cluster == 5, "Winterfat",
                                      ifelse(Cluster == 6 | Cluster == 7 | Cluster == 19 | Cluster == 21, "Forest",
                                             ifelse(Cluster == 8 | Cluster == 9 | Cluster == 10 | Cluster == 11, "Western Wheat",
                                                    ifelse(Cluster == 12 | Cluster == 20, "Black Sage",
                                                           ifelse(Cluster == 13 | Cluster == 14 | Cluster == 15 | Cluster == 16, "Bunchgrass", "NA")))))))

# Within functional group groups
# Sagebrush
sites.assigned.1030 %>%
  filter(ClusterGroup == "Sagebrush") %>%
  ggplot(aes(x = as.factor(Cluster), y = S, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1")) +
  stat_compare_means(comparisons = list(c(1, 2), c(1, 3), c(2, 3)))
sagebrush <- filter(sites.assigned.1030, Cluster == 1 | Cluster == 2 | Cluster == 3)
kruskal.test(Gap2 ~ Cluster, data = sagebrush)
pairwise.wilcox.test(sagebrush$Gap2, sagebrush$Cluster)

# Winterfat
sites.assigned.1030 %>%
  filter(ClusterGroup == "Winterfat") %>%
  ggplot(aes(x = as.factor(Cluster), y = Gap2, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("plum4",
                               "plum3")) +
  stat_compare_means(comparisons = list(c(1, 2)))
winterfat <- filter(sites.assigned.1030, Cluster == 4 | Cluster == 5)
kruskal.test(Gap2 ~ Cluster, data = winterfat)
pairwise.wilcox.test(winterfat$Gap2, winterfat$Cluster)

# Forest
sites.assigned.1030 %>%
  filter(ClusterGroup == "Forest") %>%
  ggplot(aes(x = as.factor(Cluster), y = S, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("tan4", "tan3", "chocolate1", "firebrick1")) +
  stat_compare_means(comparisons = list(c(1, 2), c(1, 3), c(1, 4), c(2, 3), c(2, 4), c(3, 4)))
trees <- filter(sites.assigned.1030, Cluster == 6 | Cluster == 7 | Cluster == 17 | Cluster == 19)
kruskal.test(S ~ Cluster, data = trees)
pairwise.wilcox.test(trees$S, trees$Cluster)

# WW
sites.assigned.1030 %>%
  filter(ClusterGroup == "Western Wheat") %>%
  ggplot(aes(x = as.factor(Cluster), y = S, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("indianred4", "indianred3", 
                               "palevioletred1", "pink1")) +
  stat_compare_means(comparisons = list(c(1, 2), c(1, 3), c(1, 4), c(2, 3), c(2, 4), c(3, 4)))
ww <- filter(sites.assigned.1030, Cluster == 8 | Cluster == 9 | Cluster == 10 | Cluster == 11)
kruskal.test(Gap2 ~ Cluster, data = ww)
pairwise.wilcox.test(ww$Gap2, ww$Cluster)

# Black sage
sites.assigned.1030 %>%
  filter(ClusterGroup == "Black Sage") %>%
  ggplot(aes(x = as.factor(Cluster), y = S, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("snow4", "gray83")) +
  labs(x = "Vegetation Community", y = "Bare Soil (%)") +
  theme(legend.position = "none", aspect.ratio=10/5) +
  stat_compare_means(comparisons = list(c(1, 2)))
sites.assigned.1030 %>%
  filter(ClusterGroup == "Black Sage") %>%
  ggplot(aes(x = as.factor(Cluster), y = Gap2, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("snow4", "gray83"), 
                    labels = c("12: Black sagebrush/perennial grass", "20: Black sagebrush/bare soil")) +
  labs(x = "Vegetation Community", y = "Proportion of Intercanopy Gap > 100 cm", 
       fill = "Vegetation Community") +
  stat_compare_means(comparisons = list(c(1, 2)))
bs <- filter(sites.assigned.1030, Cluster == 12 | Cluster == 18)
kruskal.test(Gap2 ~ Cluster, data = bs)
pairwise.wilcox.test(bs$Gap2, bs$Cluster)

# Reassign high S plots
sites.assigned.107 <- sites.assigned.107 %>%
  mutate(Cluster = ifelse(Cluster == 12 & S > 30, 20, Cluster))

temp <- sites.assigned.107 %>%
  filter(Cluster == 12 | Cluster == 20) %>%
  group_by(Cluster) %>%
  summarise(minS = min(S),
            maxS = max(S),
            meanS = mean(S),
            minG = min(Gap2),
            maxG = max(Gap2),
            meanG = mean(Gap2))

# Write csv file with mean gap and soil 
structure.inds <- sites.assigned.1030 %>%
  group_by(Cluster) %>%
  summarise(MeanS = mean(S),
            MinS = min(S),
            MaxS = max(S),
            SdS = sd(S),
            MeanGap2 = mean(Gap2),
            MinG = min(Gap2),
            MaxG = max(Gap2),
            SdG = sd(Gap2))
write.csv(structure.inds, "structure.inds.csv")


# Bunchgrass
sites.assigned.1030 %>%
  filter(ClusterGroup == "Bunchgrass") %>%
  ggplot(aes(x = as.factor(Cluster), y = Gap2, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1", "black")) +
  stat_compare_means(comparisons = list(c(1, 2), c(1, 3), c(1, 4), c(1,5), c(2, 3), c(2, 4), c(2,5), c(3, 4), c(3,5), c(4,5)))
bg <- filter(sites.assigned.1030, Cluster == 13 | Cluster == 14 | Cluster == 15 | Cluster == 16 | Cluster == 20)
kruskal.test(Gap2 ~ Cluster, data = bg)
pairwise.wilcox.test(bg$Gap2, bg$Cluster)




# Thresholds: min and max S and Gap2 across clusters
structure.inds <- sites.assigned.107 %>%
  group_by(Cluster) %>%
  summarise(MinSoil = min(S),
            MaxSoil = max(S),
            MeanSoil = mean(S),
            MinGap = min(Gap2),
            MaxGap = max(Gap2),
            MeanGap = mean(Gap2))

litter.inds <- sites.assigned.107 %>%
  group_by(Cluster) %>%
  summarise(MinL = min(L),
            MaxL = max(L),
            MinWL = min(WL),
            MaxWL = max(WL),
            MinTL = min(TL),
            MaxTL = max(TL))




ggplot(sitesgroup.clusts, aes(fill = as.factor(Cluster), y = Count, x = SiteGroup)) +
  geom_bar(position = "fill", stat = "identity") + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1", "goldenrod3", "gray", "darkorange1")) +
  theme(axis.text.x = element_text(angle = 90))




# Site Group Plots
sites.assigned.107 %>%
  ggplot(aes(x = SiteGroup, y = PH_30cm, fill = SiteGroup)) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("orangered3", "paleturquoise1", "paleturquoise3", "paleturquoise4",  
                               "deepskyblue", "deepskyblue3",
                               "palegreen1", "palegreen3", 
                               "palegreen4", "darkolivegreen")) +
  theme(axis.text.x = element_text(angle = 90))


# Summarize env vars
env.sitegroups <- sites.assigned.1030 %>%
  group_by(SiteGroup) %>%
  summarise(MinElev = min(Elevation),
            MaxElev = max(Elevation),
            MeanElev = mean(Elevation),
            SDElev = sd(Elevation),
            MedElev = median(Elevation),
            MinAvgPrecip = min(AvgPrecip),
            MaxAvgPrecip = max(AvgPrecip),
            MeanAvgPrecip = mean(AvgPrecip),
            SDAvgPrecip = sd(AvgPrecip),
            MedAvgPrecip = median(AvgPrecip),
            MinEff = min(MaxEff),
            MaxEff = max(MaxEff),
            MeanEff= mean(MaxEff),
            SDMaxEff = sd(MaxEff),
            MedMaxEff = median(MaxEff),
            MinEffD = min(HZUpperMaxEff),
            MaxEffD = max(HZUpperMaxEff),
            MeanEffD = mean(HZUpperMaxEff),
            SDEffD = sd(HZUpperMaxEff),
            MedEffD = median(HZUpperMaxEff),
            MinSlope = min(Slope),
            MaxSlope = max(Slope),
            MeanSlope = mean(Slope),
            SDSlope = sd(Slope),
            MedSlope = median(Slope),
            MinPH = min(PH_30R),
            MaxPH = max(PH_30R),
            MeanPH = mean(PH_30R),
            SDPH = sd(PH_30R),
            MedPH = median(PH_30R),
            MinDepth = min(Depth),
            MaxDepth = max(Depth),
            MeanDepth = mean(Depth),
            SDDepth = sd(Depth),
            MedDepth = median(Depth))
env.sitegroups.long <- gather(env.sitegroups, Indicator, Value, MinElev:MedDepth)
write.csv(env.sitegroups, "env.sitegroups.csv")
write.csv(env.sitegroups.long, "env.sitegroups.long.csv")

# Treatments within site groups
treated <- filter(sites.assigned.1030, TreatCat != "N")
table(treated$Cluster)
treated <- mutate(treated, TreatName = ifelse(TreatCat == "C", "Chemical",
                                              ifelse(TreatCat == "F", "Fire",
                                                     ifelse(TreatCat == "M" | TreatCat == "MS", "Mechanical", "NA"))))
treated <- mutate(treated, ClustName = ifelse(Cluster == 3, "3: Big sagebrush/bare soil",
                                              ifelse(Cluster == 6, "6: Pinon forest",
                                                     ifelse(Cluster == 7, "7: Mixed forest",
                                                            ifelse(Cluster == 8, "8: Western wheat/C4 bunchgrass",
                                                                   ifelse(Cluster == 9, "9: Western wheat/big sagebrush",
                                                                          ifelse(Cluster == 10, "10: Western wheat/bare soil",
                                                                                 ifelse(Cluster == 11, "11: Invaded grassland/large gaps",
                                                                                        ifelse(Cluster == 13, "13: Perennial bunchgrass",
                                                                                               ifelse(Cluster == 14, "14: Perennial bunchgrass/subshrub",
                                                                                                      ifelse(Cluster == 15, "15: Invaded bunchgrass", 
                                                                                                             ifelse(Cluster == 16, "16: Grass/shrub/subshrub/large gaps", "19: Perennial grass/shrub/post-fire"))))))))))))

table(treated$ClustName)

treated$ClustName <- factor(treated$ClustName, levels = c("3: Big sagebrush/bare soil", "6: Pinon forest", "7: Mixed forest",
                                                          "8: Western wheat/C4 bunchgrass", "9: Western wheat/big sagebrush",
                                                          "10: Western wheat/bare soil", "11: Invaded grassland/large gaps", "13: Perennial bunchgrass", 
                                                          "14: Perennial bunchgrass/subshrub", "15: Invaded bunchgrass", "16: Grass/shrub/subshrub/large gaps",
                                                          "19: Perennial grass/shrub/post-fire"))
treat.count <- treated %>%
  group_by(TreatName, SiteGroup, ClustName) %>%
  summarize(Count = n())

# What is mean perennial grass cover in chemical treatments?
chemical <- filter(treated, TreatName == "Chemical")
chemical <- chemical %>%
  mutate(PG = Achnatherum.B + Agropyron.B + Aristida.B + Blepharoneuron.B + Bouteloua.B + Bouteloua.R +
           Distichlis.R + Elymus.B + Elymus.R + Festuca.B + Hesperostipa.B + Koeleria.B + Muhlenbergia.B +
           Piptatheropsis.B + Psathyrostachus.B + Sporobolus.B)
chem.sum <- chemical %>%
  summarise(MPG = mean(PG),
            SDPG = sd(PG),
            MBS = mean(S),
            SDBS = sd(S),
            MG = mean(Gap2),
            SDG = sd(Gap2))

mech <- filter(treated, TreatName == "Mechanical")
mech <- mech %>%
  mutate(PG = Achnatherum.B + Agropyron.B + Aristida.B + Blepharoneuron.B + Bouteloua.B + Bouteloua.R +
           Distichlis.R + Elymus.B + Elymus.R + Festuca.B + Hesperostipa.B + Koeleria.B + Muhlenbergia.B +
           Piptatheropsis.B + Psathyrostachus.B + Sporobolus.B)
mech.sum <- mech%>%
  summarise(MPG = mean(PG),
            SDPG = sd(PG),
            MBS = mean(S),
            SDBS = sd(S),
            MG = mean(Gap2),
            SDG = sd(Gap2))



fire <- filter(treated, TreatName == "Fire")
fire  <- fire  %>%
  mutate(PG = Achnatherum.B + Agropyron.B + Aristida.B + Blepharoneuron.B + Bouteloua.B + Bouteloua.R +
           Distichlis.R + Elymus.B + Elymus.R + Festuca.B + Hesperostipa.B + Koeleria.B + Muhlenbergia.B +
           Piptatheropsis.B + Psathyrostachus.B + Sporobolus.B)
fire.sum <- fire %>%
  summarise(MPG = mean(PG),
            SDPG = sd(PG),
            MBS = mean(S),
            SDBS = sd(S),
            MG = mean(Gap2),
            SDG = sd(Gap2))

treat.sums <- treated %>%
  group_by(TreatName) %>%
  summarise(MPG = mean(PG),
            SDPG = sd(PG),
            MSh = mean(Shrub),
            SDSh = sd(Shrub),
            MTr = mean(Tree),
            SDTr = sd(Tree),
            MRes = mean(Resprout),
            SDRes = sd(Resprout),
            MSub = mean(Subshrub),
            SDSub = sd(Subshrub),
            MNox = mean(Nox),
            SDNox = sd(Nox),
            MBS = mean(S),
            SDBS = sd(S),
            MG = mean(Gap2),
            SDG = sd(Gap2),
            ML = mean(L),
            SDL = sd(L),
            MWL = mean(WL),
            SDWL = sd(WL),
            MTL = mean(TL),
            SDTL = sd(TL))
# Make long
treat.sums.long.broad <- treat.sums %>%
  gather(Ind, Value, 2:23)
write.csv(treat.sums.long.broad, "treat.sums.long.broad.csv")
# How many treatments have invasive species?
temp <- filter(treated, Nox > 0.00)




names(treated)
treat.sums <- treated %>%
  group_by(TreatName) %>%
  mutate(PG = Achnatherum.B + Agropyron.B + Aristida.B + Blepharoneuron.B + Bouteloua.B + Bouteloua.R +
           Distichlis.R + Elymus.B + Elymus.R + Festuca.B + Hesperostipa.B + Koeleria.B + Muhlenbergia.B + 
           Piptatheropsis.B + Pleuraphis.B + Poa.B + Psathyrostachus.B + Sporobolus.B) %>%
  summarise(minPG = min(PG),
            maxPG = max(PG),
            minSLN = min(SLN),
            maxSLN = max(SLN),
            minNox = min(Nox),
            maxNox = max(Nox),
            minS = min(S),
            maxS = max(S),
            minGap2 = min(Gap2),
            maxGap2 = max(Gap2),
            minL = min(L),
            maxL = max(L),
            minWL = min(WL),
            maxWL = max(WL),
            minTL = min(TL),
            maxTL = max(TL))

treat.count <- treated %>%
  group_by(TreatName, ClustName) %>%
  summarise(Count = n())

ggplot(treat.count, aes(fill = as.factor(ClustName), x = TreatName, y = Count)) + geom_bar(position = "stack", stat = "identity") +
  scale_fill_manual(values = c("darkseagreen1", "tan3", "tan4", "indianred4", "indianred3", "palevioletred1", "pink1", 
                               "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1",
                               "firebrick1"))  +
  labs(x = "Treatment Type", y = "Number of Plots", 
       fill = "Vegetation Communities") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 10),  
        axis.title.x = element_text(face = "bold"), axis.title.y = element_text(face = "bold"),
        legend.title = element_text(size = 10, face = "bold"), legend.text = element_text(size = 10))
# How many of the plots in invaded sites were in treatments?
sites.assigned.107 <- mutate(sites.assigned.107, TreatName = ifelse(TreatCat == "C", "Chemical",
                                                                    ifelse(TreatCat == "F", "Fire",
                                                                           ifelse(TreatCat == "M" | TreatCat == "MS", "Mechanical", "None"))))


temp <- sites.assigned.107 %>%
  group_by(Cluster, TreatName) %>%
  summarise(count = n())



# Mechanical treatments produce the most variable results
# Facet by site?
treat.count.sites <- treated %>%
  group_by(SiteGroup, TreatName, ClustName) %>%
  summarize(Count = n())
ggplot(treat.count.sites, aes(fill = ClustName, x = TreatName, y = Count)) + geom_bar(position = "fill", stat = "identity") +
  scale_fill_manual(values = c("darkseagreen1", "tan3", "tan4", "indianred4", "indianred3", "palevioletred1", "pink1", 
                               "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1",
                               "firebrick1"))  +
  labs(x = "Treatment Type", y = "Proportion of Treatment", 
       fill = "Vegetation Cluster") +
  theme(axis.title.x = element_text(face = "bold"), axis.title.y = element_text(face = "bold"),
        legend.title = element_text(size = 14, face = "bold"), legend.text = element_text(size = 12),
        strip.text.x = element_text(size = 11)) +
  theme(axis.text.x = element_text(angle = 90)) +
  facet_wrap(~ SiteGroup)

# Stacks for each treatment
names(treated)
treated.sites <- treated %>%
  group_by(TreatName, SiteGroup, Cluster) %>%
  summarise(Count = n())
ggplot(treated.sites, aes(fill = as.factor(Cluster), y = Count, x = SiteGroup)) +
  geom_bar(position = "stack", stat = "identity") + 
  scale_fill_manual(values = c("darkseagreen1", "tan3", "tan4", "indianred4", "indianred3", "palevioletred1", "pink1", 
                               "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1",
                               "firebrick1")) +
  theme(axis.text.x = element_text(angle = 90)) +
  facet_wrap(~ TreatName)
# Plotting separately rather than facet wrapping
chem.sites <- treated %>%
  filter(TreatName == "Chemical") %>%
  group_by(SiteGroup, Cluster) %>%
  summarise(Count = n())
ggplot(chem.sites, aes(fill = as.factor(Cluster), y = Count, x = SiteGroup)) +
  geom_bar(position = "stack", stat = "identity") + 
  scale_fill_manual(values = c("indianred4", 
                               "royalblue4", "royalblue3")) +
  theme(axis.text.x = element_text(angle = 90)) 

mech.sites <- treated %>%
  filter(TreatName == "Mechanical") %>%
  group_by(SiteGroup, Cluster) %>%
  summarise(Count = n())
ggplot(mech.sites, aes(fill = as.factor(Cluster), y = Count, x = SiteGroup)) +
  geom_bar(position = "stack", stat = "identity") + 
  scale_fill_manual(values = c("darkseagreen1", "indianred4", "indianred3", "palevioletred1", "pink1", 
                               "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  theme(axis.text.x = element_text(angle = 90)) 


fire.sites <- treated %>%
  filter(TreatName == "Fire") %>%
  group_by(SiteGroup, Cluster) %>%
  summarise(Count = n())
ggplot(fire.sites, aes(fill = as.factor(Cluster), y = Count, x = SiteGroup)) +
  geom_bar(position = "stack", stat = "identity") + 
  scale_fill_manual(values = c("tan3", "tan4", "indianred4", 
                               "royalblue4", "royalblue3",
                               "lightskyblue1",
                               "firebrick1")) +
  theme(axis.text.x = element_text(angle = 90)) 



temp <- treated %>%
  filter(TreatName == "Mechanical") %>%
  group_by(Cluster) %>%
  summarise(Count = n())


# Broader functional groups in sites
names(sites.assigned.1030)
sites.assigned.1030 <- sites.assigned.1030 %>%
  mutate(PG = Achnatherum.B + Agropyron.B + Aristida.B + Blepharoneuron.B + Bouteloua.B + Bouteloua.R +
           Distichlis.R + Elymus.B + Elymus.R + Festuca.B + Hesperostipa.B + Koeleria.B + Muhlenbergia.B +
           Piptatheropsis.B + Pleuraphis.B + Poa.B + Psathyrostachus.B + Sporobolus.B,
         Shrub = Artemisia.arbuscula + Artemisia.filifolia + Artemisia.nova + Artemisia.tridentata + Atriplex +
           Cercocarpus + Fallugia + Ribes + Rosa + Rhus,
         Tree = Juniperus.monosperma + Juniperus.scopulorum + Pinus.edulis + Pinus.ponderosa + Pseudotsuga + 
           Quercus + Abies,
         Resprout = Chrysothamnus + Ericameria + Gutierrezia,
         Subshrub = Artemisia.frigida + Kraschenninikovia.)
site.sums.broad <- sites.assigned.1030 %>%
  select(PG, Shrub, Tree, Resprout, Subshrub, Cluster, SiteGroup) %>%
  gather(Species, MeanCover, PG:Subshrub, factor_key = FALSE) %>%
  group_by(SiteGroup, Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(mean))
site.sumssd.broad <- sites.assigned.1030 %>%
  select(PG, Shrub, Tree, Resprout, Subshrub, Cluster, SiteGroup) %>%
  gather(Species, SDCover, PG:Subshrub, factor_key = FALSE) %>%
  group_by(SiteGroup, Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(sd))
site.sums.broad <- left_join(site.sums.broad, site.sumssd.broad)
write.csv(site.sums.broad, "site.sums.broad.csv")


# Count treatment types in sites/clusters
unique(sites.assigned.1030$SiteGroup)
site5 <- sites.assigned.1030 %>%
  filter(SiteGroup == "5: Mesic Loamy Plains") %>%
  group_by(Cluster, TreatCat) %>%
  summarise(Count = n())




# STM building 
site2lowprecip <- site2 %>%
  select(PrimaryKey, PlotID, Year, AvgPrecip, Cluster, TreatCat, TreatType, TreatDate, TimeSince) %>%
  filter(AvgPrecip < 320) %>%
  arrange(Cluster, TreatCat)

site2highprecip <- site2 %>%
  select(PrimaryKey, PlotID, Year, AvgPrecip, Cluster, TreatCat, TreatType, TreatDate, TimeSince) %>%
  filter(AvgPrecip > 315) %>%
  arrange(Cluster, TreatCat)

site5 <- sites.assigned.1030 %>%
  filter(SiteGroup == "5: Mesic Loamy Plains") %>%
  select(PrimaryKey, PlotID, Year, AvgPrecip, Cluster, TreatCat, TreatType, TreatDate, TimeSince) %>%
  arrange(Cluster, TreatCat)

site3 <- sites.assigned.1030 %>%
  filter(SiteGroup == "3: Frigid Alkaline Plains") %>%
  select(PrimaryKey, PlotID, Year, AvgPrecip, Cluster, TreatCat, TreatType, TreatDate, TimeSince) %>%
  arrange(Cluster, TreatCat)
