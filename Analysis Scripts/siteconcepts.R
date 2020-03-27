setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")


library(tidyverse)
library(vegan)
library(cluster)

high.mems.2 <- mutate(high.mems, TreatCat2 = ifelse(TreatCat == "M" | TreatCat == "MS", "M", high.mems$TreatCat))
# Split by concepts
c1 <- filter(high.mems, PH_30cm < 73)
table(c1$Cluster)
c1sum <- c1 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())
min(c1$Elevation)
max(c1$Elevation)
min(c1$AvgPrecip)


c2 <- filter(high.mems, PH_30cm == 73 & Depth < 60 | PH_30cm == 74 & Depth < 60)
table(c2$Cluster)
c2sum <- c2 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())

c3 <- filter(high.mems, PH_30cm == 73 & Depth > 59 | PH_30cm == 74 & Depth > 59)
table(c3$Cluster)
c3sum <- c3 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())

c4 <- filter(high.mems, Elevation < 2267 & PH_30cm > 74)
table(c4$Cluster)
c4sum <- c4 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())

c5 <- filter(high.mems, Elevation > 2266 & Elevation < 2338 & Slope < 4.5 & PH_30cm > 82) 
table(c5$Cluster)
c5sum <- c5 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())

c6 <- filter(high.mems, Elevation > 2266 & Elevation < 2338 & Slope < 4.5 & PH_30cm > 74 & PH_30cm < 83)
table(c6$Cluster)
c6sum <- c6 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())

c7 <- filter(high.mems, Elevation > 2266 & Elevation < 2338 & Slope > 4.4 & PH_30cm > 74 & PH_30cm < 83 & Depth < 70)
table(c7$Cluster)
c7sum <- c7 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())



c8 <- filter(high.mems, Elevation > 2266 & Elevation < 2338 & Slope > 4.4 & PH_30cm > 74 & PH_30cm < 83 & Depth > 69)
table(c8$Cluster)
c8sum <- c8 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())


c9 <- filter(high.mems, Elevation > 2337  & PH_30cm > 80 & Depth < 70)
table(c9$Cluster)
c9sum <- c9 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())



c10 <- filter(high.mems, Elevation > 2337  & PH_30cm > 80 & Depth > 69)
c10sum <- c10 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())




c11 <- filter(high.mems, Elevation > 2337 & Elevation < 2520  & PH_30cm > 74 & PH_30cm < 81 & Slope < 2.2)
c11sum <- c11 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())

c12sum <- high.mems %>%
  filter(Elevation > 2337 & Elevation < 2520  & PH_30cm > 74 & PH_30cm < 81 & Slope > 2.2) %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())


c13sum <- high.mems %>%
  filter(Elevation > 2337 & Elevation < 2520  & PH_30cm > 80) %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())



c14sum <- high.mems %>%
  filter(Elevation > 2519  & PH_30cm > 75) %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())

min(c2$Elevation)
min(c3$Elevation)




high.mems.assign <- high.mems %>%
  mutate(Site = ifelse(PH_30cm < 73, "C1",
                       ifelse(PH_30cm > 72 & PH_30cm < 75 & Depth < 60, "C2",
                              ifelse(PH_30cm > 72 & PH_30cm < 75 & Depth > 59, "C3",
                                     ifelse(Elevation < 2267 & PH_30cm > 74, "C4",
                                            ifelse(Elevation > 2266 & Elevation < 2338 & Slope < 4.5 & PH_30cm > 82, "C5",
                                                   ifelse(Elevation > 2266 & Elevation < 2338 & Slope < 4.5 & PH_30cm > 74 & PH_30cm < 83, "C6",
                      ifelse(Elevation > 2266 & Elevation < 2338 & Slope > 4.4 & Depth < 70, "C7",
                             ifelse(Elevation > 2266 & Elevation < 2338 & Slope > 4.4 & Depth > 69, "C8",
                                ifelse(Elevation > 2337 & PH_30cm > 80 & Depth < 70, "C9",
                                    ifelse(Elevation > 2337 & PH_30cm > 80 & Depth > 69, "C10",
                                           ifelse(Elevation > 2337 & Elevation < 2521 & PH_30cm > 74 & PH_30cm < 81 & Slope < 2.2, "C11",
                                                  ifelse(Elevation > 2337 & Elevation < 2521 & PH_30cm > 74 & PH_30cm < 81 & Slope > 2.2, "C12",
                                                         ifelse(Elevation > 2337 & Elevation < 2521 & PH_30cm > 80, "C13",
                                                                ifelse(Elevation > 2519 & PH_30cm > 74 & PH_30cm < 81, "C14", "N")))))))))))))))



concept.sum <- high.mems.assign %>%
  group_by(Site, MLRA) %>%
  summarize(Count = n())
sum(concept.sum$Count)

filter(concept.sum, Site == "C14")

write.csv(high.mems.assign, "high.mems.assign.csv")

temp <- select(high.mems.assign, PlotID, Site)
temp <- arrange(temp, Site, PlotID)


low.sites <- low.mems %>%
  mutate(Site = ifelse(PH_30cm < 73, "C1",
                       ifelse(PH_30cm > 72 & PH_30cm < 75 & Depth < 60, "C2",
                              ifelse(PH_30cm > 72 & PH_30cm < 75 & Depth > 59, "C3",
                                     ifelse(Elevation < 2267 & PH_30cm > 74, "C4",
                                            ifelse(Elevation > 2266 & Elevation < 2338 & Slope < 4.5 & PH_30cm > 82, "C5",
                                                   ifelse(Elevation > 2266 & Elevation < 2338 & Slope < 4.5 & PH_30cm > 74 & PH_30cm < 83, "C6",
                                                          ifelse(Elevation > 2266 & Elevation < 2338 & Slope > 4.4 & Depth < 70, "C7",
                                                                 ifelse(Elevation > 2266 & Elevation < 2338 & Slope > 4.4 & Depth > 69, "C8",
                                                                        ifelse(Elevation > 2337 & PH_30cm > 80 & Depth < 70, "C9",
                                                                               ifelse(Elevation > 2337 & PH_30cm > 80 & Depth > 69, "C10",
                                                                                      ifelse(Elevation > 2337 & Elevation < 2521 & PH_30cm > 74 & PH_30cm < 81 & Slope < 2.2, "C11",
                                                                                             ifelse(Elevation > 2337 & Elevation < 2521 & PH_30cm > 74 & PH_30cm < 81 & Slope > 2.2, "C12",
                                                                                                    ifelse(Elevation > 2337 & Elevation < 2521 & PH_30cm > 80, "C13",
                                                                                                           ifelse(Elevation > 2519 & PH_30cm > 74 & PH_30cm < 81, "C14", "N")))))))))))))))
temp <- filter(low.sites, Site == "N")

names(lowmems.assign)
low.mems.assign <- select(lowmems.assign, PrimaryKey, PlotID, Cluster = Final.Cluster)
names(low.sites)
low.sites <- select(low.sites, PrimaryKey, PlotID, TreatCat, Site)

low.sites <- left_join(low.sites, low.mems.assign)
low.sites <- na.omit(low.sites)

low.sums <- low.sites %>%
  group_by(Site, TreatCat, Cluster) %>%
  summarize(Count = n())
