# Plots have been assigned to veg concepts
# This script is testing some ESD concept criteria from the management key being developed

# Set working directory and load packages
setwd("C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables")
library(tidyverse)

# Read in required tables
analysis.table.assigned <- read.csv("analysis.table.assigned.csv")
# Check what variables are available
names(analysis.table.assigned)
# Add LPI fragment estimates to analysis.table
lpi.indicators.wide <- (read.csv("lpi.indicators.wide.csv"))
names(lpi.indicators.wide)
frags <- select(lpi.indicators.wide, PrimaryKey, BR, BY, CB, GR)
analysis.table.assigned <- left_join(analysis.table.assigned, frags)
# Add elevation in feet
analysis.table.assigned$ElevationFT <- analysis.table.assigned$Elevation*3.281
# Filter out plots that are in the mountain malpais strata
mtnmal <- read.csv("mtnmalbuff.csv")
analysis.table.assigned <- subset(analysis.table.assigned, !(analysis.table.assigned$PrimaryKey %in% mtnmal$PrimaryKey))


# Shallow rangeland sites
sites.assigned.shallow <- analysis.table.assigned %>%
  filter(Depth < 51 & ElevationFT < 8300) %>%
  mutate(Site = ifelse(MaxFrags > 15 & Eff0 < 4, "Rocky Foothills",
                       ifelse(MaxFrags > 15 & Eff0 > 3, "Basalt Hill", "NA")))
names(sites.assigned.shallow)
s.a.shallow.summary <- select(sites.assigned.shallow, PrimaryKey, PlotID, Site, Cluster,
                              TreatCat, Slope, Elevation, ElevationFT, MLRA, SurfGR:Depth, Clay0:GR)

x <- filter(s.a.shallow.summary, Site == "NA")
# Those not matched are shallow, nonskeletal
basalthill <- filter(s.a.shallow.summary, Site == "Basalt Hill")
rockyfoothills <- filter(s.a.shallow.summary, Site == "Rocky Foothills")

sites.assigned.deep.skel <- analysis.table.assigned %>%
  filter(Depth > 50 & SurfaceFrags > 15) %>%
  mutate(Site = ifelse(MaxFrags > 35 & SurfGR > SurfCB & SurfGR > SurfST, "Gravelly Slopes",
                       ifelse(MaxFrags < 35 & SurfGR > SurfCB & SurfGR > SurfST, "Foothills",
                       ifelse(Slope < 3 & SurfCB > SurfGR | SurfST > SurfGR, "Stony Loam", "NA"))))
  
s.a.deep.skel.summary <- select(sites.assigned.deep.skel, PrimaryKey, PlotID, Site, Cluster,
                              TreatCat, Slope, Elevation, ElevationFT, MLRA, SurfGR:Depth, Clay0:GR)
stonyloam <- filter(s.a.deep.skel.summary, Site == "Stony Loam")
grslopes <- filter(s.a.deep.skel.summary, Site == "Gravelly Slopes")
foothills <- filter(s.a.deep.skel.summary, Site == "Foothills")
