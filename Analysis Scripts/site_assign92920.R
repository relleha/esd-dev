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

