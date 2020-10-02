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

temp <- sites.assigned.929 %>%
  filter(is.na(Site)) %>%
  select(PrimaryKey, PlotID, Site, Cluster, Elevation, AvgPrecip, Depth, PH_30R, HZUpperMaxEff, MaxEff)



write.csv(sites.assigned.929, "sites.assigned.929.csv")

sites.assigned.929 <- read.csv("sites.assigned.929.csv")

sites.assigned.929 <- select(sites.assigned.929, -X)
table(sites.assigned.929$Site)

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

ggplot(sites.assigned.929, aes(x = as.factor(SiteName), y = TempMin, fill = as.factor(SiteName))) + 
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
  geom_bar(position = "fill", stat = 'identity')


# Clusters by site
sites.clusts <- sites.assigned.929 %>%
  group_by(SiteName, Cluster) %>%
  summarise(Count = n())

ggplot(sites.clusts, aes(fill = as.factor(Cluster), y = Count, x = SiteName)) +
  geom_bar(position = "stack", stat = "identity") + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                    "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                    "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                    "steelblue2", "lightskyblue1", "goldenrod3", "gray", "darkorange1"))



# Kruskal-wallis testing for significant differences
kruskal.test(TempMin ~ SiteName, data = sites.assigned.929)
# Elevation is significant across many
# AvgPrecip is significant - there are distinct,intuitive groups
# Depth is significant - 9 from all except 7 - this test doesn't seem very good though?
# 9 and 11 form a group, significant with everyone else but not each other, otherwise few

# Pairwise comparison
pairwise.wilcox.test(sites.assigned.929$TempMin, sites.assigned.929$SiteName)



temp <- filter(sites.assigned.929, Artemisia.nova > 0)
min(temp$AvgPrecip)
min(sites.assigned.929$AvgPrecip)
