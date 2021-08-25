# Plots have been assigned to veg concepts
# This script is testing some ESD concept criteria from the management key being developed


# Set working directory and load packages
setwd("C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables")
library(tidyverse)

# Read in required tables
sites.assigned <- read.csv("sites.assigned.32321.csv")
sites.assigned <- select(sites.assigned, -X)
# Check what variables are available
names(sites.assigned)
# Add LPI fragment estimates
lpi.indicators.wide <- (read.csv("lpi.indicators.wide.csv"))
names(lpi.indicators.wide)
frags <- select(lpi.indicators.wide, PrimaryKey, BR, BY, CB, GR)
sites.assigned <- left_join(sites.assigned, frags)
# Add elevation in feet
sites.assigned$ElevationFT <- sites.assigned$Elevation*3.281
# Filter out plots that are in the mountain malpais strata
mtnmal <- read.csv("mtnmalbuff.csv")
sites.assigned <- subset(sites.assigned, !(sites.assigned$PrimaryKey %in% mtnmal$PrimaryKey))
# Filter out plots with high cover of ATCA2 or ERNA10
atcaerna <- sites.assigned %>%
  filter(Atriplex > 0 | Ericameria > 0) %>%
  filter(TreatCat != "F") %>%
  filter(Cluster > 7)
sites.assigned <- subset(sites.assigned, !(sites.assigned$PrimaryKey %in% atcaerna$PrimaryKey))
atcaerna <- mutate(atcaerna, ESConcept = ifelse(Slope < 3 & MaxFrags < 15, "Swale",
                                      ifelse(Slope < 10 & MaxFrags > 20 & ElevationFT < 8300, "Mountain Outwash",
                                             ifelse(Slope > 4 & Elevation > 8000, "Foothill Loam", "NA"))))



# Split my concepts into ecological sites by soil features
unique(sites.assigned$SiteGroup)
unique(sites.assigned$Slope_Shape)
mesicalkplains <- filter(sites.assigned, SiteGroup == "1: Gorge Rim" | SiteGroup ==
                           "2: Mesic Alkaline Plains")
mesicalkplains <- mesicalkplains %>%
  mutate(ESConcept = ifelse(Slope > 4 & SurfaceFrags > 20 | 
                            SurfaceFrags > 20 & Slope_Shape == "LV" |
                            SurfaceFrags > 20 & Slope_Shape == "CV" |
                            SurfaceFrags > 20 & Slope_Shape == "VV" |
                            SurfaceFrags > 20 & Slope_Shape == "VC" | 
                            SurfaceFrags > 20 & Slope_Shape == "VL", "Gravelly Slopes",
                              ifelse(Slope < 5 & SurfaceFrags > 20, "Stony Loam",
                                ifelse(Slope < 5 & SurfaceFrags < 20, "Loamy", "NA"))))

m.a.pl.summary <- select(mesicalkplains, PrimaryKey, PlotID, ESConcept, SiteGroup, Cluster, 
                         ClusterGroup, ElevationFT, Elevation, Slope, MLRA, SurfGR:Depth,
                         Clay0:PSC, BR:GR)
x <- filter(m.a.pl.summary, ESConcept == "NA")


mesicloamy <- sites.assigned %>%
  filter(SiteGroup == "5: Mesic Loamy Plains") %>%
  mutate(ESConcept = ifelse(Slope < 4 & MaxFrags < 20, "Swale",
                            ifelse(ElevationFT < 8000 & Depth < 55 & SurfaceFrags > 20, "Malpais",
                                   ifelse(ElevationFT > 8000 & Slope > 3 & Depth > 50, "Foothill Loam", "NA"))))
m.l.summary <- select(mesicloamy, PrimaryKey, PlotID, ESConcept, SiteGroup, Cluster, 
                         ClusterGroup, ElevationFT, Elevation, Slope, MLRA, SurfGR:Depth,
                         Clay0:PSC, BR:GR)
x <- filter(m.l.summary, ESConcept == "NA")

frigidalk <- sites.assigned %>%
  filter(SiteGroup == "3: Frigid Alkaline Plains") %>%
  mutate(ESConcept = ifelse(Eff0 > 3, "Limy Bench",
                             ifelse(Eff0 < 4 & ElevationFT > 8000 & Ericameria > 0 |
                                    Eff0 < 4 & ElevationFT > 8000 & Atriplex > 0, "Mountain Outwash", "NA")))
f.alk.summary <- select(frigidalk, PrimaryKey, PlotID, ESConcept, SiteGroup, Cluster, 
                                       ClusterGroup, ElevationFT, Elevation, Slope, MLRA, SurfGR:Depth,
                                       Clay0:PSC, BR:GR)
x <- filter(frigidalk, Ericameria > 0 | Atriplex > 0)
x <- select(x, PrimaryKey, PlotID, ESConcept, SiteGroup, Cluster, Ericameria, Atriplex,
            ClusterGroup, ElevationFT, Elevation, Slope, MLRA, SurfGR:Depth,
            Clay0:PSC, BR:GR)

frigidloam <- sites.assigned %>%
  filter(SiteGroup == "6: Frigid Loamy Plains") %>%
  mutate(ESConcept = ifelse(Slope < 4 & MaxFrags < 20, "Swale",
                            ifelse(Slope > 4 & ElevationFT > 8000, "Foothill Loam",
                                   ifelse(SurfaceFrags > 20 & Elevation < 8300, "Mountain Outwash", "NA"))))
f.l.summary <- select(frigidloam, PrimaryKey, PlotID, ESConcept, SiteGroup, Cluster, 
                        ClusterGroup, ElevationFT, Elevation, Slope, MLRA, SurfGR:Depth,
                        Clay0:PSC, BR:GR)



# Join all groups
esconcepts <- atcaerna %>%
  rbind(mesicalkplains) %>%
  rbind(mesicloamy) %>%
  rbind(frigidalk) %>%
  rbind(frigidloam)

table(esconcepts$ESConcept)

# Frequency distributions
library(ggplot2)
library(ggridges)
esconcepts <- filter(esconcepts, ESConcept != "NA")
ggplot(esconcepts, aes(x = Eff15, y = ESConcept, fill = ESConcept)) +
  geom_density_ridges()

x <- filter(esconcepts, ESConcept == "Swale")
# Remove plots in black sage
esconcepts <- filter(esconcepts, ClusterGroup != "Black Sage")
# Save csv
write.csv(esconcepts, "esconcepts82521.csv")


# Make summary tables
esconcept.means <- esconcepts %>%
  select(Abies:Yucca, S, Gap2, ESConcept, Cluster) %>%
  gather(Species, MeanCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(ESConcept, Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(mean))

esconcept.mins <- esconcepts %>%
  select(Abies:Yucca, S, Gap2, ESConcept, Cluster) %>%
  gather(Species, MinCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(ESConcept, Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(min)) 
  

esconcept.maxs <- esconcepts %>%
  select(Abies:Yucca, S, Gap2, ESConcept, Cluster) %>%
  gather(Species, MaxCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(ESConcept, Cluster, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(max))

# Join summary tables
esconcept.summary <- esconcept.mins %>%
  inner_join(esconcept.means) %>%
  inner_join(esconcept.maxs) %>%
  filter(MeanCover > 0 | MinCover > 0 | MaxCover > 0) %>%
  mutate_if(is.numeric, round, digits = 2)

# Write to csv
write.csv(esconcept.summary, "esconcept.summary.82521.csv")

# Pull species richness in
sprich <- read.csv("sprich.csv")
sprich.codes <- read.csv("sprich.codes.csv")

sprich <- left_join(sprich, sprich.codes)
sprich <- select(sprich, -X)

concepts <- select(esconcepts, PrimaryKey, ESConcept, Cluster)

sprich <- left_join(sprich, concepts)
sprich <- filter(sprich, !is.na(ESConcept))
# Write to csv
write.csv(sprich, "sprich.esconcepts.82521.csv")
