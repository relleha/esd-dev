# Assigning plots to sites based on CART 9/24/20
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")

library(tidyverse)


# THIS IS NOW A MESS AND NEEDS TO BE REDONE
# SHOULD JUST BUILD STARTING WITH GROUPS WHERE ROCK OUTCROP IS INCLUDED

# Combine 20 and 21, and create new site group for rock outcrop
sites.assigned.1030 <- sites.assigned.1030 %>%
  mutate(Cluster = ifelse(Cluster == 20 | Cluster == 21, 20, Cluster))
sites.assigned.1030$SiteGroup <- as.character(sites.assigned.1030$SiteGroup)
sites.assigned.1030 <- sites.assigned.1030 %>%
  mutate(SiteGroup = ifelse(Cluster == 20, "11: Rock Outcrop", sites.assigned.1030$SiteGroup))

# In this rendition, I used the original community assignments but filtered out multisite
# Building sites.assigned
analysis.table.assigned <- read.csv("analysis.table.assigned.csv")
analysis.table.assigned <- select(analysis.table.assigned, -X)


sites.assigned.1030 <- analysis.table.assigned %>%
  mutate(Site = ifelse(Elevation < 2335 & Elevation > 2266 & HZUpperMaxEff < 26 & AvgPrecip < 334, 1,
                       ifelse(Elevation < 2335 & Elevation > 2266 & HZUpperMaxEff < 26 & AvgPrecip > 333, 2,
                              ifelse(Elevation < 2335 & Elevation > 2266 & HZUpperMaxEff > 25, 3,
                                     ifelse(Elevation < 2267, 4,
                                            ifelse(Elevation > 2334 & PH_30R < 7.5, 5,
                                                   ifelse(Elevation > 2541 & PH_30R < 8 & PH_30R > 7.4, 6,
                                                          ifelse(Elevation > 2334 & PH_30R < 8 & Elevation < 2542 & Depth < 60, 7,
                                                                 ifelse(Elevation > 2334 & PH_30R < 8 & Elevation < 2542 & Depth > 59, 8,
                                                                        ifelse(Elevation > 2334 & PH_30R > 7.9, 9, NA))))))))))




table(sites.assigned.1030$Site)
temp <- filter(sites.assigned.1030, is.na(Site))
# Plots across sites
# Recode to reorder more logically
sites.assigned.1030 <- sites.assigned.1030 %>%
  mutate(SiteName = ifelse(Site == 1, 2, 
                           ifelse(Site == 2, 6, 
                                  ifelse(Site == 3, 4,
                                         ifelse(Site == 4, 1,
                                                ifelse(Site == 5, 9,
                                                       ifelse(Site == 6, 5,
                                                              ifelse(Site == 7, 7,
                                                                     ifelse(Site == 8, 8,
                                                                            ifelse(Site == 9, 3, NA))))))))))

sites.assigned.1030 <- select(sites.assigned.1030, -Site)

# Change cluster names
# Bring back in rock outcrop sites
analysis.table.assigned <- read.csv("analysis.table.assigned.992020.csv")
analysis.table.assigned <- select(analysis.table.assigned, -X)
names(analysis.table.assigned)
stony <- filter(analysis.table.assigned, Cluster == 17 | Cluster == 18)
# MTN 200 clearly multisite
# 139 with high membership values, 74 fuzzy
# 4 removed for being multisite, 56 assigned to clusters 1-16
# 14 assigned to new communities
stony <- filter(stony, PlotID != "MTN-200")
# Compare discrepencies in columns
library(arsenal)
summary(comparedf(sites.assigned.1030, stony))
stony <- select(stony, -FinalPSC)
# Add variables ph_30
stony <- stony %>%
  mutate(PH_30R = ifelse(PH_30cm == 78 | PH_30cm == 80 | PH_30cm == 81, 8.0, 8.5)) %>%
  mutate(SiteName = 11) %>%
  select(-Site) %>%
  mutate(Cluster = 20)
summary(comparedf(sites.assigned.1030, stony))

sites.assigned.1030 <- rbind(sites.assigned.1030, stony)

write.csv(sites.assigned.1030, "sites.assigned.1030.csv")




# Change cluster names to be continuous
sites.assigned.1030 <- mutate(sites.assigned.1030, Cluster = ifelse(Cluster == 19, 17,
                                                                  ifelse(Cluster == 20, 18,
                                                                         ifelse(Cluster == 21, 19, Cluster))))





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







# Change cluster names
sites.assigned.107 <- mutate(sites.assigned.107, Cluster = ifelse(Cluster == 19, 17,
                                                                  ifelse(Cluster == 20, 18,
                                                                         ifelse(Cluster == 21, 19, Cluster))))





#  Calculate dom species for extra clusters and rock outcrop
allgroups.mean <- sites.assigned.1030 %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster) %>%
  gather(Species, MeanCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(mean))

allgroups.min <- sites.assigned.1030 %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster) %>%
  gather(Species, MinCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(min))

allgroups.max <- sites.assigned.1030 %>%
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
PK <- select(sites.assigned.1030, PrimaryKey, Cluster)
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

allgroups.sums.freq <- full_join(allgroups.sums, sprich.count)
write.csv(allgroups.sums.freq, "allgroups.sums.freq.csv")

# Summarize for sites AND states
allgroups.mean <- sites.assigned.1030 %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster, SiteGroup) %>%
  gather(Species, MeanCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(SiteGroup, Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(mean))

allgroups.min <- sites.assigned.1030 %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster, SiteGroup) %>%
  gather(Species, MinCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(SiteGroup, Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(min))

allgroups.max <- sites.assigned.1030 %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster, SiteGroup) %>%
  gather(Species, MaxCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(SiteGroup, Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(max))

allgroups.sd <- sites.assigned.1030 %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster, SiteGroup) %>%
  gather(Species, SDCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(SiteGroup, Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(sd))

allgroups.sums <- allgroups.mean %>%
  inner_join(allgroups.min) %>%
  inner_join(allgroups.max) %>%
  inner_join(allgroups.sd) %>%
  filter(MeanCover > 0 | MinCover > 0 | MaxCover > 0)
write.csv(allgroups.sums, "allgroups.sites.sums.csv")


# Would have to recalculate numbers for site and group
sprich <- read.csv("sprich.wide.2019.csv")
sprich <- select(sprich, -X)
PK <- select(sites.assigned.1030, PrimaryKey, Cluster, SiteGroup)
sprich.count <- left_join(sprich, PK, by = "PrimaryKey")
sprich.count <- subset(sprich.count, sprich.count$PrimaryKey %in% PK$PrimaryKey)
sprich.count <- sprich.count %>%
  dplyr::select(Cluster, Abies:Yucca) %>%
  gather(Species, Count, Abies:Yucca) %>%
  filter(Count > 0) 

sprich.count <- sprich.count %>%
  group_by(SiteGroup, Cluster, Species) %>%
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



# Count clusters within sites
temp <- filter(sites.assigned.1030, SiteGroup == "1: Gorge Rim, 36")
table(temp$Cluster)

# Calculate summary for stony site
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


# Just for now, change rock outcrop plots as needed so plots plot nicely
table(sites.assigned.1030$Cluster)
temp <- filter(sites.assigned.1030, Cluster == 20)


sites.assigned.1030 <- sites.assigned.1030 %>%
  mutate(Cluster = ifelse(Cluster == 17 | Cluster == 18, 50,
                          ifelse(Cluster == 19, 17,
                                 ifelse(Cluster == 20, 18,
                                        ifelse(Cluster == 21, 19, Cluster)))))

sites.assigned.1030 <- mutate(sites.assigned.1030, Cluster = ifelse(Cluster == 50, 20, Cluster))

sites.assigned.1030 <- select(sites.assigned.1030, -198)

write.csv(sites.assigned.1030, "sites.assigned.1030.csv")


# Update site name for concept 1
sites.assigned.1030$SiteGroup <- as.character(sites.assigned.1030$SiteGroup)
sites.assigned.1030 <- mutate(sites.assigned.1030, SiteGroup = ifelse(SiteGroup == "1: Gorge Rim, 36", "1: Gorge Rim", SiteGroup))
table(sites.assigned.1030$SiteGroup)                                                                  
sites.assigned.1030$SiteGroup <- as.factor(sites.assigned.1030$SiteGroup)
