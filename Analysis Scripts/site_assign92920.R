# Assigning plots to sites based on CART 9/24/20
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")

library(tidyverse)

# In this rendition, I used the original community assignments but filtered out rock outcrop and multisite

analysis.table.assigned <- read.csv("analysis.table.assigned.csv")
analysis.table.assigned <- select(analysis.table.assigned, -X)

all.assigned <- read.csv("all.assigned.csv")
table(all.assigned$Cluster)

sites.assigned.929 <- analysis.table.assigned %>%
  mutate(Site = ifelse(Elevation < 2335 & Elevation > 2266 & HZUpperMaxEff < 26 & AvgPrecip < 334, 1,
                       ifelse(Elevation < 2335 & Elevation > 2266 & HZUpperMaxEff < 26 & AvgPrecip > 333, 2,
                              ifelse(Elevation < 2335 & Elevation > 2266 & HZUpperMaxEff > 25, 3,
                                     ifelse(Elevation < 2267, 4,
                                            ifelse(Elevation > 2334 & PH_30R < 7.5, 5,
                                                   ifelse(Elevation > 2541 & PH_30R < 8 & PH_30R > 7.4, 6,
                                                          ifelse(Elevation > 2334 & PH_30R < 8 & Elevation < 2542 & Depth < 60, 7,
                                                                 ifelse(Elevation > 2334 & PH_30R < 8 & Elevation < 2542 & Depth > 59, 8,
                                                                        ifelse(Elevation > 2334 & PH_30R > 7.9 & MaxEff < 5, 9,
                                                                               ifelse(Elevation > 2478 & PH_30R > 7.9 & MaxEff > 4, 10,
                                                                                      ifelse(Elevation > 2334 & PH_30R > 7.9 & MaxEff > 4 & Elevation < 2479, 11, NA))))))))))))
    
    
    
    
table(sites.assigned.929$Site)

# Plots across sites
# Recode to compare like sites
sites.assigned.929 <- sites.assigned.929 %>%
  mutate(SiteName = ifelse(Site == 1, 2, 
                           ifelse(Site == 2, 8, 
                                  ifelse(Site == 3, 3,
                                         ifelse(Site == 4, 1,
                                                ifelse(Site == 5, 11,
                                                       ifelse(Site == 6, 6,
                                                              ifelse(Site == 7, 9,
                                                                     ifelse(Site == 8, 10,
                                                                            ifelse(Site == 9, 5,
                                                                                   ifelse(Site == 10, 7,
                                                                                          ifelse(Site == 11, 4, NA))))))))))))



write.csv(sites.assigned.929, "sites.assigned.929.csv")



# Analysis/visualizations
sites.assigned.929 <- read.csv("sites.assigned.929.csv")
sites.assigned.929 <- select(sites.assigned.929, -X)
table(sites.assigned.929$Site)

# Looking at discrete sites
site1 <- filter(sites.assigned.929, Site == 1)
table(site1$Cluster)
site1.sums.mlra <- site1 %>%
  group_by(MLRA, Cluster) %>%
  summarise(Count = n())
site1.51 <- filter(site1, MLRA == 51)
table(site1.51$Cluster)

site2 <- filter(sites.assigned.929, Site == 2)
table(site2$Cluster)

site3 <- filter(sites.assigned.929, Site == 3)
table(site3$Cluster)
site3.sums.mlra <- site3 %>%
  group_by(MLRA, Cluster) %>%
  summarise(Count = n())

site4 <- filter(sites.assigned.929, Site == 4)
table(site4$Cluster)

Site5 <- filter(sites.assigned.929, Site == 5)
table(Site5$Cluster)

site6 <- filter(sites.assigned.929, Site == 6)
table(site6$Cluster)

site7 <- filter(sites.assigned.929, Site == 7)
table(site7$Cluster)

site8 <- filter(sites.assigned.929, Site == 8)
table(site8$Cluster)

site9 <- filter(sites.assigned.929, Site == 9)
table(site9$Cluster)
site9.sums.mlra <- site9 %>%
  group_by(MLRA, Cluster) %>%
  summarise(Count = n())

site10 <- filter(sites.assigned.929, Site == 10)
table(site10$Cluster)

site11 <- filter(sites.assigned.929, Site == 11)
table(site11$Cluster)
site11.sums.mlra <- site11 %>%
  group_by(MLRA, Cluster) %>%
  summarise(Count = n())





# Plots
ggplot(sites.assigned.929, aes(x = as.factor(SiteName), y = SandEst15, fill = as.factor(SiteName))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("orangered3", "paleturquoise1", "paleturquoise4", "deepskyblue", "deepskyblue3",
                               "orchid4", "rosybrown", "palegreen1", "palegreen3", 
                               "palegreen4", "darkolivegreen")) +
  geom_point(alpha = 0.5) 
names(sites.assigned.929)

sites.assigned.929 %>%
  filter(Frags30 < 100) %>%
  ggplot(aes(x = as.factor(SiteName), y = HZUpperMaxEff, fill = as.factor(SiteName))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("orangered3", "paleturquoise1", "paleturquoise4", "deepskyblue", "deepskyblue3",
                               "orchid4", "rosybrown", "palegreen1", "palegreen3", 
                               "palegreen4", "darkolivegreen")) +
  geom_point(alpha = 0.5) 

names(sites.assigned.929)
  

# Figures
# PSCs by site
sites.pscs <- sites.assigned.929 %>%
  group_by(SiteName, PSC) %>%
  summarise(Count = n())

ggplot(sites.pscs, aes(fill = PSC, y = Count, x = SiteName)) +
  geom_bar(position = "stack", stat = 'identity')


temp <- filter(sites.assigned.929, Site == 8 & PSC == "sandy")
# Clusters by site
sites.clusts <- sites.assigned.929 %>%
  group_by(Site, Cluster) %>%
  summarise(Count = n())

ggplot(sites.clusts, aes(fill = as.factor(Cluster), y = Count, x = Site)) +
  geom_bar(position = "stack", stat = "identity") + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                    "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                    "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                    "steelblue2", "lightskyblue1", "goldenrod3", "gray", "darkorange1")) +
  theme(axis.text.x = element_text(angle = 90))



names(sites.assigned.929)
# Kruskal-wallis testing for significant differences
kruskal.test(MaxFrags ~ Site, data = sites.assigned.929)
# Elevation is significant across many
# AvgPrecip is significant - there are distinct,intuitive groups
# Depth is significant - 9 from all except 7 - this test doesn't seem very good though?
# 9 and 11 form a group, significant with everyone else but not each other, otherwise few

# Pairwise comparison
pairwise.wilcox.test(sites.assigned.929$MaxFrags, sites.assigned.929$Site)
# Make compact letters
library(ggpubr)

# Clusters
ggplot(sites.assigned.929, aes(x = as.factor(Cluster), y = S, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1", "chocolate1", "gray83", "firebrick1")) +
  geom_hline(yintercept = mean(sites.assigned.929$S), linetype = 2) +
  stat_compare_means(method = "kruskal.test", ref.group = ".all.") 


# Add dominant species groups
sites.assigned.929 <- sites.assigned.929 %>%
  mutate(ClusterGroup = ifelse(Cluster == 1 | Cluster == 2 | Cluster == 3, "Sagebrush",
                               ifelse(Cluster == 4 | Cluster == 5, "Winterfat",
                                      ifelse(Cluster == 6 | Cluster == 7 | Cluster == 19 | Cluster == 21, "Forest",
                                             ifelse(Cluster == 8 | Cluster == 9 | Cluster == 10 | Cluster == 11, "Western Wheat",
                                                    ifelse(Cluster == 12 | Cluster == 20, "Black Sage",
                                                           ifelse(Cluster == 13 | Cluster == 14 | Cluster == 15 | Cluster == 16, "Bunchgrass", "NA")))))))

# Within functional group groups
# Sagebrush
sites.assigned.929 %>%
  filter(ClusterGroup == "Sagebrush") %>%
  ggplot(aes(x = as.factor(Cluster), y = Gap2, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1")) +
  stat_compare_means(comparisons = list(c(1, 2), c(1, 3), c(2, 3)))

# Winterfat
sites.assigned.929 %>%
  filter(ClusterGroup == "Winterfat") %>%
  ggplot(aes(x = as.factor(Cluster), y = Gap2, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("plum4",
                               "plum3")) +
  stat_compare_means(comparisons = list(c(1, 2)))

# Forest
sites.assigned.929 %>%
  filter(ClusterGroup == "Forest") %>%
  ggplot(aes(x = as.factor(Cluster), y = S, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("tan4", "tan3", "chocolate1", "firebrick1")) +
  stat_compare_means(comparisons = list(c(1, 2), c(1, 3), c(1, 4), c(2, 3), c(2, 4), c(3, 4)))

# WW
sites.assigned.929 %>%
  filter(ClusterGroup == "Western Wheat") %>%
  ggplot(aes(x = as.factor(Cluster), y = Gap2, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("indianred4", "indianred3", 
                               "palevioletred1", "pink1")) +
  stat_compare_means(comparisons = list(c(1, 2), c(1, 3), c(1, 4), c(2, 3), c(2, 4), c(3, 4)))

# Black sage
sites.assigned.929 %>%
  filter(ClusterGroup == "Black Sage") %>%
  ggplot(aes(x = as.factor(Cluster), y = Gap2, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("snow4", "gray83")) +
  stat_compare_means(comparisons = list(c(1, 2)))
# Reassign high S plots
sites.assigned.929 <- sites.assigned.929 %>%
  mutate(Cluster = ifelse(Cluster == 12 & S > 30, 20, Cluster))



# Bunchgrass
sites.assigned.929 %>%
  filter(ClusterGroup == "Bunchgrass") %>%
  ggplot(aes(x = as.factor(Cluster), y = Gap2, fill = as.factor(Cluster))) +
  geom_boxplot() +
  scale_fill_manual(values = c("royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  stat_compare_means(comparisons = list(c(1, 2), c(1, 3), c(1, 4), c(2, 3), c(2, 4), c(3, 4)))


temp <- filter(sites.assigned.929, Cluster == 20)


# Thresholds: min and max S and Gap2 across clusters
structure.inds <- sites.assigned.929 %>%
  group_by(Cluster) %>%
  summarise(MinSoil = min(S),
            MaxSoil = max(S),
            MinGap = min(Gap2),
            MaxGap = max(Gap2))

litter.inds <- sites.assigned.929 %>%
  group_by(Cluster) %>%
  summarise(MinL = min(L),
            MaxL = max(L),
            MinWL = min(WL),
            MaxWL = max(WL),
            MinTL = min(TL),
            MaxTL = max(TL))

temp <- filter(sites.assigned.929, Cluster != 19 & Cluster != 20 & Cluster != 21)



# Regroup east/west plains
sites.assigned.929 <- rename(sites.assigned.929, SiteOld = Site, Site = SiteName)
sites.assigned.929 <- mutate(sites.assigned.929, SiteGroup = ifelse(Site == 1, "1: Gorge Rim, 36",
                                                                    ifelse(Site == 2 & MLRA == 36 | Site == 2 & MLRA == 51 & Cluster == 3| Site == 4 & MLRA == 36 | Site == 4 & MLRA == 48 | Site == 4 & MLRA == 51 & Cluster == 2 | Site == 5 & MLRA == 36 | Site == 5 & MLRA == 51 & Cluster == 2 | Site == 5 & MLRA == 51 & Cluster == 3, "2: Limy Plains, 36",
                                                                           ifelse(Site == 2 & MLRA == 51 | Site == 4 & MLRA == 51 | Site == 5 & MLRA == 51 | Site == 7 & MLRA == 51, "3: Limy Plains, 51",
                                                                                  ifelse(Site == 3 & MLRA == 36, "5: Loamy Plains, 36",
                                                                                         ifelse(Site == 3 & MLRA == 51, "6: Loamy Plains, 51",
                                                                                                ifelse(Site == 5 & MLRA == 48 | Site == 7 & MLRA == 48 | Site == 6, "4: Limy Plains, 48",
                                                                                                                     ifelse(Site == 8, "7: Volcanic Fan",
                                                                                                                            ifelse(Site == 9, "9: Shallow Footslopes",
                                                                                                                                   ifelse(Site == 10, "8: Deep Footslopes",
                                                                                                                                          ifelse(Site == 11, "10: Volcanic Slopes", NA)))))))))))

temp <- filter(sites.assigned.929, is.na(SiteGroup))
temp <- select(temp, PrimaryKey, PlotID, MLRA, Site, SiteGroup, Cluster)

sitesgroup.clusts <- sites.assigned.929 %>%
  group_by(SiteGroup, Cluster) %>%
  summarise(Count = n())

sitesgroup.clusts$SiteGroup <- factor(sitesgroup.clusts$SiteGroup, levels = c("1: Gorge Rim, 36", "2: Limy Plains, 36",
                                                                              "3: Limy Plains, 51", "4: Limy Plains, 48",
                                                                              "5: Loamy Plains, 36", "6: Loamy Plains, 51",
                                                                              "7: Volcanic Fan", "8: Deep Footslopes",
                                                                              "9: Shallow Footslopes", "10: Volcanic Slopes"))

sites.assigned.929$SiteGroup <- factor(sites.assigned.929$SiteGroup, levels = c("1: Gorge Rim, 36", "2: Limy Plains, 36",
                                                                              "3: Limy Plains, 51", "4: Limy Plains, 48",
                                                                              "5: Loamy Plains, 36", "6: Loamy Plains, 51",
                                                                              "7: Volcanic Fan", "8: Deep Footslopes",
                                                                              "9: Shallow Footslopes", "10: Volcanic Slopes"))


ggplot(sitesgroup.clusts, aes(fill = as.factor(Cluster), y = Count, x = SiteGroup)) +
  geom_bar(position = "stack", stat = "identity") + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1", "goldenrod3", "gray", "darkorange1")) +
  theme(axis.text.x = element_text(angle = 90))

sitegroups.mlras <- sites.assigned.929 %>%
  group_by(SiteGroup, MLRA) %>%
  summarise(Count = n())


# Site Group Plots
sites.assigned.929 %>%
  ggplot(aes(x = as.factor(SiteGroup), y = Depth, fill = as.factor(SiteGroup))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("orangered3", "paleturquoise1", "paleturquoise3", "paleturquoise4",  
                               "deepskyblue", "deepskyblue3",
                               "palegreen1", "palegreen3", 
                               "palegreen4", "darkolivegreen")) +
  theme(axis.text.x = element_text(angle = 90))


sitegroups.pscs <- sites.assigned.929 %>%
  group_by(SiteGroup, PSC) %>%
  summarise(Count = n())
ggplot(sitegroups.pscs, aes(fill = PSC, y = Count, x = SiteGroup)) +
  geom_bar(position = "fill", stat = 'identity') +
  theme(axis.text.x = element_text(angle = 90))

# Soil textures
soil.standarddepths <- read.csv("soil.data.newvars.csv")
sitegroups.textures <- sites.assigned.929 %>%
  group_by(SiteGroup, Texture30) %>%
  summarise(Count = n())
sitegroups.textures$Texture30 <- as.factor(sitegroups.textures$Texture30)
ggplot(sitegroups.textures, aes(fill = Texture30, y = Count, x = SiteGroup)) +
  geom_bar(position = "fill", stat = 'identity') +
  theme(axis.text.x = element_text(angle = 90))



# Summarize env vars
env.sitegroups <- sites.assigned.929 %>%
  group_by(SiteGroup) %>%
  summarise(MinElev = min(Elevation),
            MaxElev = max(Elevation),
            MinAvgPrecip = min(AvgPrecip),
            MaxAvgPrecip = max(AvgPrecip),
            MinEff = min(MaxEff),
            MaxEff = max(MaxEff),
            MinEffD = min(HZUpperMaxEff),
            MaxEffD = max(HZUpperMaxEff),
            MinSlope = min(Slope),
            MaxSlope = max(Slope),
            MinPH = min(PH_30R),
            MaxPH = max(PH_30R))


# Treatments within site groups
treated <- filter(sites.assigned.929, TreatCat != "N")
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
  group_by(TreatName, ClustName) %>%
  summarize(Count = n())
ggplot(treat.count, aes(fill = ClustName, x = TreatName, y = Count)) + geom_bar(position = "fill", stat = "identity") +
  scale_fill_manual(values = c("darkseagreen1", "tan3", "tan4", "indianred4", "indianred3", "palevioletred1", "pink1", 
                               "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1",
                                  "firebrick1"))  +
  labs(title = "Vegetation clusters within treatments", x = "Treatment Type", y = "Proportion of Treatment", 
       fill = "Vegetation Cluster") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16),  
        axis.title.x = element_text(face = "bold"), axis.title.y = element_text(face = "bold"),
        legend.title = element_text(size = 14, face = "bold"), legend.text = element_text(size = 12))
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


