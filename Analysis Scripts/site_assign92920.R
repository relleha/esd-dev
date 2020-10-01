# Assigning plots to sites based on CART 9/24/20
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")

library(tidyverse)

# In this rendition, I used the original community assignments but filtered out rock outcrop and multisite

analysis.table.assigned <- read.csv("analysis.table.assigned.csv")
analysis.table.assigned <- select(analysis.table.assigned, -X)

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
  mutate(SiteName = ifelse(Site == 1, 1, 
                           ifelse(Site == 3, 2, 
                                  ifelse(Site == 9, 3,
                                         ifelse(Site == 11, 4,
                                                ifelse(Site == 6, 5,
                                                       ifelse(Site == 2, 6,
                                                              ifelse(Site == 7, 7,
                                                                     ifelse(Site == 8, 8,
                                                                            ifelse(Site == 5, 9,
                                                                                   ifelse(Site == 10, 10,
                                                                                          ifelse(Site == 4, 11, NA))))))))))))

ggplot(sites.assigned.929, aes(x = as.factor(SiteName), y = Clay30, fill = as.factor(SiteName))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("paleturquoise1", "paleturquoise4", "royalblue1", "paleturquoise2",
                               "orchid4", "rosybrown", "palegreen1", "palegreen3", 
                               "palegreen4", "rosybrown4", "orangered3")) +
  geom_point(alpha = 0.5) 
names(sites.assigned.929)

sites.assigned.929 %>%
  filter(Clay30 < 999) %>%
  ggplot(aes(x = as.factor(SiteName), y = , fill = as.factor(SiteName))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("paleturquoise1", "paleturquoise4", "royalblue1", "paleturquoise2",
                               "orchid4", "rosybrown", "palegreen1", "palegreen3", 
                               "palegreen4", "rosybrown4", "orangered3")) +
  geom_point(alpha = 0.5) 
names(sites.assigned.929)
  