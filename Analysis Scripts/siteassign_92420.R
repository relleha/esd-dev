# Assigning plots to sites based on CART 9/24/20
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")

library(tidyverse)

# In this rendition, I used the original community assignments but filtered out quercus (only occurring at high elevation),
# rock outcrop and rock outcrop invaded, and multisite plots
# Then used average precip, slope, elevation, depth, ph_30, clay30, and eff15 (last two not selected though)

sites.assigned.924 <- analysis.table.assigned %>%
  mutate(Site = ifelse(PH_30cm < 76 & Depth < 50, 1,
                       ifelse(PH_30cm < 76 & Depth > 49 & AvgPrecip < 371, 2,
                              ifelse(PH_30cm < 76 & Depth > 49 & AvgPrecip > 370, 3,
                ifelse(PH_30cm > 75 & Elevation < 2332 & Elevation > 2266 & AvgPrecip < 334, 4,
                       ifelse(PH_30cm > 75 & Elevation < 2332 & Elevation > 2266 & AvgPrecip > 333, 5,
                              ifelse(PH_30cm > 75 & Elevation < 2267, 6,
                ifelse(PH_30cm > 76 & Elevation > 2331 & PH_30cm > 80, 7,
                       ifelse(PH_30cm > 76 & Elevation > 2331 & PH_30cm < 81 & Elevation > 2510, 8,
                              ifelse(PH_30cm > 76 & Elevation > 2331 & PH_30cm < 81 & Elevation < 2511, 9, NA))))))))))
table(sites.assigned.924$Site)

temp <- sites.assigned.924 %>%
  filter(is.na(Site)) %>%
  select(PrimaryKey, PlotID, Site, Cluster, Elevation, AvgPrecip, Depth, PH_30cm)

# Assign manually
sites.assigned.924[131, 3] = 9
sites.assigned.924[182, 3] = 8
sites.assigned.924[190, 3] = 8


write.csv(sites.assigned.924, "sites.assigned.924.csv")
