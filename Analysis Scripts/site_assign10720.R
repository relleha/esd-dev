# Assigning plots to sites based on CART 9/24/20
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")

library(tidyverse)

sites.assigned.1030 <- read.csv("sites.assigned.1030.csv")
sites.assigned.1030 <- select(sites.assigned.1030, -X)

# In this rendition, I used the original community assignments but filtered out rock outcrop and multisite

analysis.table.assigned <- read.csv("analysis.table.assigned.csv")
analysis.table.assigned <- select(analysis.table.assigned, -X)

all.assigned <- read.csv("all.assigned.csv")
table(all.assigned$Cluster)

sites.assigned.107 <- analysis.table.assigned %>%
  mutate(Site = ifelse(Elevation < 2335 & Elevation > 2266 & HZUpperMaxEff < 26 & AvgPrecip < 334, 1,
                       ifelse(Elevation < 2335 & Elevation > 2266 & HZUpperMaxEff < 26 & AvgPrecip > 333, 2,
                              ifelse(Elevation < 2335 & Elevation > 2266 & HZUpperMaxEff > 25, 3,
                                     ifelse(Elevation < 2267, 4,
                                            ifelse(Elevation > 2334 & PH_30R < 7.5, 5,
                                                   ifelse(Elevation > 2541 & PH_30R < 8 & PH_30R > 7.4, 6,
                                                          ifelse(Elevation > 2334 & PH_30R < 8 & Elevation < 2542 & Depth < 60, 7,
                                                                 ifelse(Elevation > 2334 & PH_30R < 8 & Elevation < 2542 & Depth > 59, 8,
                                                                        ifelse(Elevation > 2334 & PH_30R > 7.9, 9, NA))))))))))




table(sites.assigned.107$Site)
temp <- filter(sites.assigned.107, is.na(Site))
# Plots across sites
# Recode to compare like sites
sites.assigned.107 <- sites.assigned.107 %>%
  mutate(SiteName = ifelse(Site == 1, 2, 
                           ifelse(Site == 2, 6, 
                                  ifelse(Site == 3, 4,
                                         ifelse(Site == 4, 1,
                                                ifelse(Site == 5, 9,
                                                       ifelse(Site == 6, 5,
                                                              ifelse(Site == 7, 7,
                                                                     ifelse(Site == 8, 8,
                                                                            ifelse(Site == 9, 3, NA))))))))))




# Plots
ggplot(sites.assigned.107, aes(x = as.factor(SiteName), y = Elevation, fill = as.factor(SiteName))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("orangered3", "paleturquoise1", "paleturquoise4", "deepskyblue", "deepskyblue3",
                               "orchid4", "rosybrown", "palegreen1", "palegreen3", 
                               "palegreen4", "darkolivegreen")) +
  geom_point(alpha = 0.5) 


# Figures
# PSCs by site
sites.pscs <- sites.assigned.107 %>%
  group_by(SiteName, PSC) %>%
  summarise(Count = n())

ggplot(sites.pscs, aes(fill = PSC, y = Count, x = SiteName)) +
  geom_bar(position = "stack", stat = 'identity')

# Clusters by site
sites.clusts <- sites.assigned.107 %>%
  group_by(SiteName, Cluster) %>%
  summarise(Count = n())

ggplot(sites.clusts, aes(fill = as.factor(Cluster), y = Count, x = SiteName)) +
  geom_bar(position = "stack", stat = "identity") + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1", "goldenrod3", "gray", "darkorange1")) +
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



# Add dominant species groups
sites.assigned.107 <- sites.assigned.107 %>%
  mutate(ClusterGroup = ifelse(Cluster == 1 | Cluster == 2 | Cluster == 3, "Sagebrush",
                               ifelse(Cluster == 4 | Cluster == 5, "Winterfat",
                                      ifelse(Cluster == 6 | Cluster == 7 | Cluster == 19 | Cluster == 21, "Forest",
                                             ifelse(Cluster == 8 | Cluster == 9 | Cluster == 10 | Cluster == 11, "Western Wheat",
                                                    ifelse(Cluster == 12 | Cluster == 20, "Black Sage",
                                                           ifelse(Cluster == 13 | Cluster == 14 | Cluster == 15 | Cluster == 16, "Bunchgrass", "NA")))))))

# Within functional group groups
# Sagebrush
sites.assigned.107 %>%
  filter(ClusterGroup == "Sagebrush") %>%
  ggplot(aes(x = as.factor(Cluster), y = S, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1")) +
  stat_compare_means(comparisons = list(c(1, 2), c(1, 3), c(2, 3)))

# Winterfat
sites.assigned.107 %>%
  filter(ClusterGroup == "Winterfat") %>%
  ggplot(aes(x = as.factor(Cluster), y = Gap2, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("plum4",
                               "plum3")) +
  stat_compare_means(comparisons = list(c(1, 2)))

# Forest
sites.assigned.107 %>%
  filter(ClusterGroup == "Forest") %>%
  ggplot(aes(x = as.factor(Cluster), y = S, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("tan4", "tan3", "chocolate1", "firebrick1")) +
  stat_compare_means(comparisons = list(c(1, 2), c(1, 3), c(1, 4), c(2, 3), c(2, 4), c(3, 4)))

# WW
sites.assigned.107 %>%
  filter(ClusterGroup == "Western Wheat") %>%
  ggplot(aes(x = as.factor(Cluster), y = Gap2, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("indianred4", "indianred3", 
                               "palevioletred1", "pink1")) +
  stat_compare_means(comparisons = list(c(1, 2), c(1, 3), c(1, 4), c(2, 3), c(2, 4), c(3, 4)))

# Black sage
sites.assigned.107 %>%
  filter(ClusterGroup == "Black Sage") %>%
  ggplot(aes(x = as.factor(Cluster), y = S, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("snow4", "gray83")) +
  labs(x = "Vegetation Community", y = "Bare Soil (%)") +
  theme(legend.position = "none", aspect.ratio=10/5) +
  stat_compare_means(comparisons = list(c(1, 2)))
sites.assigned.107 %>%
  filter(ClusterGroup == "Black Sage") %>%
  ggplot(aes(x = as.factor(Cluster), y = Gap2, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("snow4", "gray83"), 
                    labels = c("12: Black sagebrush/perennial grass", "20: Black sagebrush/bare soil")) +
  labs(x = "Vegetation Community", y = "Proportion of Intercanopy Gap > 100 cm", 
       fill = "Vegetation Community") +
  stat_compare_means(comparisons = list(c(1, 2)))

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


# Bunchgrass
sites.assigned.107 %>%
  filter(ClusterGroup == "Bunchgrass") %>%
  ggplot(aes(x = as.factor(Cluster), y = Gap2, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  stat_compare_means(comparisons = list(c(1, 2), c(1, 3), c(1, 4), c(2, 3), c(2, 4), c(3, 4)))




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


















# Regroup east/west plains
sites.assigned.107 <- rename(sites.assigned.107, SiteOld = Site, Site = SiteName)
sites.assigned.107 <- mutate(sites.assigned.107, SiteGroup = ifelse(Site == 1, "1: Gorge Rim, 36",
                                                                    ifelse(Site == 2 & MLRA == 36 | Site == 2 & MLRA == 51 & Cluster == 3| Site == 3 & MLRA == 36 | Site == 3 & MLRA == 51 & Cluster == 2 | Site == 5 & MLRA == 51 & Cluster == 2 | Site == 5 & MLRA == 51 & Cluster == 3, "2: Mesic Alkaline Plains",
                                                                           ifelse(Site == 2 & MLRA == 51 | Site == 3 & MLRA == 51 | Site == 5 & MLRA == 51, "3: Frigid Alkaline Plains",
                                                                                  ifelse(Site == 4 & MLRA == 36, "5: Mesic Loamy Plains",
                                                                                         ifelse(Site == 4 & MLRA == 51, "6: Frigid Loamy Plains",
                                                                                                ifelse(Site == 3 & MLRA == 48 | Site == 2 & MLRA == 48 | Site == 5 & MLRA == 48, "4: Fan Remnant",
                                                                                                       ifelse(Site == 6, "7: Alluvial Fan",
                                                                                                              ifelse(Site == 7, "8: Shallow Footslopes",
                                                                                                                     ifelse(Site == 8, "9: Deep Footslopes",
                                                                                                                            ifelse(Site == 9, "10: Volcanic Cones", NA)))))))))))

temp <- filter(sites.assigned.107, SiteGroup == "2: Frigid Plains, 36")
temp <- select(temp, PrimaryKey, PlotID, MLRA, Site, SiteGroup, Cluster)


# Manually move two plots from Limy 36 that should be in Limy 48 (MLRA 48 boundary can move eastward)
# May need to change column number
sites.assigned.107$SiteGroup <- as.character(sites.assigned.107$SiteGroup)
str(sites.assigned.107)
sites.assigned.107[38, 198] = "4: Fan Remnant"
sites.assigned.107[190, 198] = "4: Fan Remnant"
sites.assigned.107[205, 198] = "4: Fan Remnant"



sitesgroup.clusts <- sites.assigned.107 %>%
  group_by(SiteGroup, Cluster) %>%
  summarise(Count = n())

sitesgroup.clusts$SiteGroup <- factor(sitesgroup.clusts$SiteGroup, levels = c("1: Gorge Rim, 36", "2: Mesic Alkaline Plains",
                                                                              "3: Frigid Alkaline Plains", "4: Fan Remnant",
                                                                              "5: Mesic Loamy Plains", "6: Frigid Loamy Plains",
                                                                              "7: Alluvial Fan", "8: Shallow Footslopes",
                                                                              "9: Deep Footslopes", "10: Volcanic Cones"))

sites.assigned.107$SiteGroup <- factor(sites.assigned.107$SiteGroup, levels = c("1: Gorge Rim, 36", "2: Mesic Alkaline Plains",
                                                                                "3: Frigid Alkaline Plains", "4: Fan Remnant",
                                                                                "5: Mesic Loamy Plains", "6: Frigid Loamy Plains",
                                                                                "7: Alluvial Fan", "8: Shallow Footslopes",
                                                                                "9: Deep Footslopes", "10: Volcanic Cones"))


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
treated <- filter(sites.assigned.107, TreatCat != "N")
table(treated$Cluster)
treated <- mutate(treated, TreatName = ifelse(TreatCat == "C", "Chemical",
                                              ifelse(TreatCat == "F", "Fire",
                                                     ifelse(TreatCat == "M" | TreatCat == "MS", "Mechanical", "NA"))))
treated <- mutate(treated, ClustName = ifelse(Cluster == 3, "3: Big sagebrush/bare soil",
                                              ifelse(Cluster == 6, "6: Pinon forest",
                                                     ifelse(Cluster == 7, "7: Mixed forest",
                                                            ifelse(Cluster == 8, "8: Western wheat/C4 bunchgrass/big sagebrush",
                                                                   ifelse(Cluster == 9, "9: Western wheat/big sagebrush",
                                                                          ifelse(Cluster == 10, "10: Western wheat/bare soil",
                                                                                 ifelse(Cluster == 11, "11: Invaded grassland",
                                                                                        ifelse(Cluster == 13, "13: Perennial bunchgrass",
                                                                                               ifelse(Cluster == 14, "14: Perennial bunchgrass/subshrub",
                                                                                                      ifelse(Cluster == 15, "15: Invaded bunchgrass", 
                                                                                                             ifelse(Cluster == 16, "16: Grass/shrub/subshrub/large gaps", "21: Post-fire"))))))))))))

table(treated$ClustName)

treated$ClustName <- factor(treated$ClustName, levels = c("3: Big sagebrush/bare soil", "6: Pinon forest", "7: Mixed forest",
                                                          "8: Western wheat/C4 bunchgrass/big sagebrush", "9: Western wheat/big sagebrush",
                                                          "10: Western wheat/bare soil", "11: Invaded grassland", "13: Perennial bunchgrass", 
                                                          "14: Perennial bunchgrass/subshrub", "15: Invaded bunchgrass", "16: Grass/shrub/subshrub/large gaps",
                                                          "21: Post-fire"))
treat.count <- treated %>%
  group_by(TreatName, SiteGroup, ClustName) %>%
  summarize(Count = n())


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
  labs(title = "Vegetation clusters within treatments", x = "Treatment Type", y = "Proportion of Treatment", 
       fill = "Vegetation Cluster") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16),  
        axis.title.x = element_text(face = "bold"), axis.title.y = element_text(face = "bold"),
        legend.title = element_text(size = 14, face = "bold"), legend.text = element_text(size = 12)) +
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


write.csv(treated, "treated.1027.csv")

write.csv(sites.assigned.107, "sites.assigned.107.csv")


sage <- sites.assigned.107 %>%
  filter(Artemisia.tridentata > 0) %>%
  group_by(SiteGroup) %>%
  summarise(MinTemp = min(TempMin),
            MaxTemp = max(TempMin),
            MinEl = min(Elevation),
            MaxEl = max(Elevation),
            MinPre = min(AvgPrecip),
            MaxPre = max(AvgPrecip))

584/25.4
330/25.4

wf <- sites.assigned.107 %>%
  filter(Kraschenninikovia. > 0) %>%
summarise(MinTemp = min(TempMin),
MaxTemp = max(TempMin),
MinEl = min(Elevation),
MaxEl = max(Elevation),
MinPre = min(AvgPrecip),
MaxPre = max(AvgPrecip))

min(sites.assigned.107$AvgPrecip)
max(sites.assigned.107$AvgPrecip)

j <- sites.assigned.107 %>%
  filter(Juniperus.scopulorum > 0) %>%
  summarise(MinTemp = min(TempMin),
            MaxTemp = max(TempMin),
            MinEl = min(Elevation),
            MaxEl = max(Elevation),
            MinPre = min(AvgPrecip),
            MaxPre = max(AvgPrecip))
j.m <- sites.assigned.107 %>%
  filter(Juniperus.monosperma > 0) %>%
  summarise(MinTemp = min(TempMin),
            MaxTemp = max(TempMin),
            MinEl = min(Elevation),
            MaxEl = max(Elevation),
            MinPre = min(AvgPrecip),
            MaxPre = max(AvgPrecip))


temp <- filter(sites.assigned.107, SiteGroup == "1: Gorge Rim" | SiteGroup == "2: Mesic Alkaline Plains" | SiteGroup == "4: Fan Remnant")
temp <- filter(temp, Cluster == 2)



# How many plots for each final cluster?
temp <- sites.assigned.107 %>%
  group_by(Cluster) %>%
  summarize(count = n())

# Change cluster names
sites.assigned.107 <- mutate(sites.assigned.107, Cluster = ifelse(Cluster == 19, 17,
                                                                  ifelse(Cluster == 20, 18,
                                                                         ifelse(Cluster == 21, 19, Cluster))))





#  Calculate dom species for extra clusters
allgroups.mean <- sites.assigned.107 %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster) %>%
  gather(Species, MeanCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(mean))

allgroups.min <- sites.assigned.107 %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster) %>%
  gather(Species, MinCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(min))

allgroups.max <- sites.assigned.107 %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster) %>%
  gather(Species, MaxCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(max))


allgroups.sums <- allgroups.mean %>%
  inner_join(allgroups.min) %>%
  inner_join(allgroups.max) %>%
  filter(MeanCover > 0 | MinCover > 0 | MaxCover > 0)
write.csv(allgroups.sums, "allgroups.sums.csv")




sprich <- read.csv("sprich.wide.2019.csv")
sprich <- select(sprich, -X)
allgroups.max <- sites.assigned.107 %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster) %>%
  gather(Species, MaxCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(max))

PK <- select(sites.assigned.107, PrimaryKey, Cluster)
sprich.count <- left_join(sprich, PK, by = "PrimaryKey")
sprich.count <- subset(sprich.count, sprich.count$PrimaryKey %in% PK$PrimaryKey)
sprich.count <- sprich.count %>%
  dplyr::select(Cluster, Abies:Yucca) %>%
  gather(Species, Count, Abies:Yucca) %>%
  filter(Count > 0) 

sprich.count <- sprich.count %>%
  group_by(Cluster, Species) %>%
  summarize(Count = n()) %>%
  mutate(Freq = ifelse(Cluster == 1, (Count*100)/9,
                            ifelse(Cluster == 2 | Cluster == 3 | Cluster == 6 | Cluster == 15, (Count*100)/15,
                                   ifelse(Cluster == 4 | Cluster == 10, (Count*100)/16,
                                          ifelse(Cluster == 5, (Count*100)/17,
                                                        ifelse(Cluster == 7, (Count*100)/11,
                                                               ifelse(Cluster == 8 | Cluster == 14, (Count*100)/13,
                                                                      ifelse(Cluster == 9 | Cluster == 12 | Cluster == 19, (Count*100)/6,
                                                                             ifelse(Cluster == 11 | Cluster == 13, (Count*100)/8,
                                                                                    ifelse(Cluster == 16, (Count*100)/10,
                                                                                           ifelse(Cluster == 17, (Count*100)/2, (Count*100)/4)))))))))))

write.csv(sprich.count, "sprich.count.all.csv")



# Check out rock outcrop site, want to include
all.assigned <- read.csv("all.assigned.csv")
analysis.table.assigned <- read.csv("analysis.table.assigned.992020.csv")
analysis.table.assigned <- select(analysis.table.assigned, -X)
names(analysis.table.assigned)
stony <- filter(analysis.table.assigned, Cluster == 17 | Cluster == 18)

stony.mean <- stony %>%
  dplyr::select(Abies:Yucca, S, Gap2, R) %>%
  gather(Species, MeanCover, Abies:R, factor_key = FALSE) %>%
  group_by(Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(mean))

stony.min <- stony %>%
  dplyr::select(Abies:Yucca, S, Gap2, R) %>%
  gather(Species, MinCover, Abies:R, factor_key = FALSE) %>%
  group_by(Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(min))

stony.max <- stony %>%
  dplyr::select(Abies:Yucca, S, Gap2, R) %>%
  gather(Species, MaxCover, Abies:R, factor_key = FALSE) %>%
  group_by(Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(max))


stony.sums <- stony.mean %>%
  inner_join(stony.min) %>%
  inner_join(stony.max) %>%
  filter(MeanCover > 0 | MinCover > 0 | MaxCover > 0)
write.csv(stony.sums, "stony.sums.csv")

sprich <- read.csv("sprich.wide.2019.csv")
sprich <- select(sprich, -X)

PK <- select(stony, PrimaryKey)
sprich.count <- subset(sprich, sprich$PrimaryKey %in% PK$PrimaryKey)
sprich.count <- sprich.count %>%
  dplyr::select(Abies:Yucca) %>%
  gather(Species, Count, Abies:Yucca) %>%
  filter(Count > 0) 

sprich.count <- sprich.count %>%
  group_by(Species) %>%
  summarize(Count = n()) %>%
  mutate(Freq = (Count*100)/5)

write.csv(sprich.count, "sprich.stony.csv")

# MTN 200 clearly multisite
# 139 with high membership values, 74 fuzzy
# 4 removed for being multisite, 56 assigned to clusters 1-16
# 14 assigned to new communities

# Add rock outcrop back in
stony <- filter(stony, PlotID != "MTN-200")
names(stony)
names(sites.assigned.107)

library(arsenal)

summary(comparedf(sites.assigned.107, stony))

sites.assigned.1030 <- select(sites.assigned.107, -SiteOld)
stony <- select(stony, -FinalPSC)
# Add variables ph_30r, clustergroup, sitegroup
stony <- stony %>%
  mutate(PH_30R = ifelse(PH_30cm == 78 | PH_30cm == 80 | PH_30cm == 81, 8.0, 8.5)) %>%
  mutate(ClusterGroup = "Bunchgrass") %>%
  mutate(SiteGroup = "11: Rock Outcrop")
summary(comparedf(sites.assigned.1030, stony))

sites.assigned.1030 <- rbind(sites.assigned.1030, stony)

write.csv(sites.assigned.1030, "sites.assigned.1030.csv")

