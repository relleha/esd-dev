# This script uses the results of classification tree analysis in JMP (partition) to assign monitoring plots to 
# ecological site concepts

# Set working directory and load packages
setwd("C:\\Users\\aheller\\Documents\\Analysis\\ESD-DEV-TOOL\\Tables")
library(tidyverse)

# Read in required tables
analysis.table.assigned <- read.csv("analysis.table.assigned.csv") # This table was created in excel from a combination
# of plots with high membership values to modal concepts and fuzzy plots that were reviewed individually
# and assigned to vegetation community concepts
# The clusters have been reordered from the original cluster numbers


###### ASSIGN ECOLOGICAL SITE CONCEPTS
# These abiotic ranges and values were taken from the results of the JMP partition analysis 
sites.assigned <- analysis.table.assigned %>%
  mutate(Site = ifelse(Elevation < 2335 & Elevation > 2266 & HZUpperMaxEff < 26 & AvgPrecip < 334, 1,
                       ifelse(Elevation < 2335 & Elevation > 2266 & HZUpperMaxEff < 26 & AvgPrecip > 333, 2,
                              ifelse(Elevation < 2335 & Elevation > 2266 & HZUpperMaxEff > 25, 3,
                                     ifelse(Elevation < 2267, 4,
                                            ifelse(Elevation > 2334 & PH_30R < 7.5, 5,
                                                   ifelse(Elevation > 2541 & PH_30R < 8 & PH_30R > 7.4, 6,
                                                          ifelse(Elevation > 2334 & PH_30R < 8 & Elevation < 2542 & Depth < 60, 7,
                                                                 ifelse(Elevation > 2334 & PH_30R < 8 & Elevation < 2542 & Depth > 59, 8,
                                                                        ifelse(Elevation > 2334 & PH_30R > 7.9, 9, NA))))))))))
# Were all plots assigned to a site?
missingdatacheck <- filter(sites.assigned, is.na(sites.assigned$Site))

# Reassign site numbers, if desired
# In this schema, they reflect a more "logical" order
sites.assigned <- sites.assigned %>%
  mutate(SiteName = ifelse(Site == 1, 2, 
                           ifelse(Site == 2, 6, 
                                  ifelse(Site == 3, 4,
                                         ifelse(Site == 4, 1,
                                                ifelse(Site == 5, 9,
                                                       ifelse(Site == 6, 5,
                                                              ifelse(Site == 7, 7,
                                                                     ifelse(Site == 8, 8,
                                                                            ifelse(Site == 9, 3, NA))))))))))
sites.assigned <- rename(sites.assigned, SiteOld = Site, Site = SiteName)




# Reassign so that sites are exclusive to MLRAs
# Plot assigned groups in ArcMap and see where boundaries are
# Regroup east/west plains
sites.assigned <- mutate(sites.assigned, SiteGroup = ifelse(Site == 1, "1: Gorge Rim",
                                                                    ifelse(Site == 2 & MLRA == 36 | Site == 2 & MLRA == 51 & Cluster == 3| Site == 3 & MLRA == 36 | Site == 3 & MLRA == 51 & Cluster == 2 | Site == 5 & MLRA == 51 & Cluster == 2 | Site == 5 & MLRA == 51 & Cluster == 3, "2: Mesic Alkaline Plains",
                                                                           ifelse(Site == 2 & MLRA == 51 | Site == 3 & MLRA == 51 | Site == 5 & MLRA == 51, "3: Frigid Alkaline Plains",
                                                                                  ifelse(Site == 4 & MLRA == 36, "5: Mesic Loamy Plains",
                                                                                         ifelse(Site == 4 & MLRA == 51, "6: Frigid Loamy Plains",
                                                                                                ifelse(Site == 3 & MLRA == 48 | Site == 2 & MLRA == 48 | Site == 5 & MLRA == 48, "4: Fan Remnant",
                                                                                                       ifelse(Site == 6, "7: Alluvial Fan",
                                                                                                              ifelse(Site == 7, "8: Shallow Footslopes",
                                                                                                                     ifelse(Site == 8, "9: Deep Footslopes",
                                                                                                                            ifelse(Site == 9, "10: Volcanic Cones", NA)))))))))))


# Check for NAs                                                                                                                            
missingdatacheck <- filter(sites.assigned, is.na(sites.assigned$SiteGroup))


# Write to csv
write.csv(sites.assigned, "sites.assigned.32321.csv")


###### CALCULATE SUMMARIES FOR STATES WITHIN SITES
# Summarize for sites AND states
all.mean <- sites.assigned %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster, SiteGroup) %>%
  gather(Species, MeanCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(SiteGroup, Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(mean))

all.min <- sites.assigned %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster, SiteGroup) %>%
  gather(Species, MinCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(SiteGroup, Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(min))

all.max <- sites.assigned %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster, SiteGroup) %>%
  gather(Species, MaxCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(SiteGroup, Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(max))

all.sd <- sites.assigned %>%
  dplyr::select(Abies:Yucca, S, Gap2, Cluster, SiteGroup) %>%
  gather(Species, SDCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(SiteGroup, Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(sd))

all.sums <- all.mean %>%
  inner_join(all.min) %>%
  inner_join(all.max) %>%
  inner_join(all.sd) %>%
  filter(MeanCover > 0 | MinCover > 0 | MaxCover > 0) %>%
  mutate_if(is.numeric, round, digits = 1)
# Save to csv
write.csv(all.sums, "all.sums.csv")

