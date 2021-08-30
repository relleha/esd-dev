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
# atcaerna <- sites.assigned %>%
  #filter(Atriplex > 0 | Ericameria > 0) %>%
  #filter(TreatCat != "F") %>%
  #filter(Cluster > 7)
#sites.assigned <- subset(sites.assigned, !(sites.assigned$PrimaryKey %in% atcaerna$PrimaryKey))
#atcaerna <- mutate(atcaerna, ESConcept = ifelse(Slope < 3 & MaxFrags < 15, "Swale",
                                      #ifelse(Slope < 10 & MaxFrags > 20 & ElevationFT < 8300, "Mountain Outwash",
                                             #ifelse(Slope > 4 & Elevation > 8000, "Foothill Loam", "NA"))))



# Split my concepts into ecological sites by soil features

# Shallows first
shallows <- sites.assigned %>%
  filter(Depth < 55) %>%
  mutate(ESConcept = ifelse(Slope < 4 & ElevationFT < 8000, "Malpais",
                            ifelse(Slope > 3 & Eff0 > 3 & Frags0 > 15 & Frags15 > 15 &
                                     Frags30 > 15, "Basalt Hill",
                      ifelse(Slope > 3 & Eff0 < 4 & ElevationFT > 8000, "Rocky Foothills", "NA"))))
shallows.summary <- select(shallows, PrimaryKey, PlotID, ESConcept, SiteGroup, Cluster, 
                         ClusterGroup, ElevationFT, Elevation, Slope, MLRA, SurfGR:Depth,
                         Clay0:PSC, BR:GR)
table(shallows$ESConcept)

sites.assigned <- subset(sites.assigned, !(sites.assigned$PrimaryKey %in% shallows$PrimaryKey))



unique(sites.assigned$SiteGroup)
unique(sites.assigned$Slope_Shape)
mesicalkplains <- filter(sites.assigned, SiteGroup == "1: Gorge Rim" | SiteGroup ==
                           "2: Mesic Alkaline Plains")
mesicalkplains <- mesicalkplains %>%
  mutate(ESConcept = ifelse(Slope > 4 & SurfaceFrags > 20 & GR > 30 & MaxFrags > 34| 
                            SurfaceFrags > 20 & Slope_Shape == "LV" & MaxFrags > 34|
                            SurfaceFrags > 20 & Slope_Shape == "CV" & MaxFrags > 34|
                            SurfaceFrags > 20 & Slope_Shape == "VV" & MaxFrags > 34|
                            SurfaceFrags > 20 & Slope_Shape == "VC" & MaxFrags > 34| 
                            SurfaceFrags > 20 & Slope_Shape == "VL"& MaxFrags > 34, "Gravelly Slopes",
                              ifelse(Slope < 5 & SurfaceFrags > 20, "Stony Loam",
                                ifelse(SurfaceFrags < 20, "Loamy", "NA"))))

m.a.pl.summary <- select(mesicalkplains, PrimaryKey, PlotID, ESConcept, SiteGroup, Cluster, 
                         ClusterGroup, ElevationFT, Elevation, Slope, MLRA, SurfGR:Depth,
                         Clay0:PSC, BR:GR)
x <- filter(m.a.pl.summary, ESConcept == "NA")

mesicloamy <- sites.assigned %>%
  filter(SiteGroup == "5: Mesic Loamy Plains")
mesicloamy <- sites.assigned %>%
  filter(SiteGroup == "5: Mesic Loamy Plains") %>%
  mutate(ESConcept = ifelse(Slope < 4 & MaxFrags < 15 & SandEst0 < 46 & SandEst15 < 46 &
                              SandEst30 < 46, "Swale",
                                   ifelse(Slope > 4, "Loamy", "NA")))
m.l.summary <- select(mesicloamy, PrimaryKey, PlotID, ESConcept, SiteGroup, Cluster, 
                         ClusterGroup, ElevationFT, Elevation, Slope, MLRA, SurfGR:Depth,
                         Clay0:PSC, BR:GR)
x <- filter(m.l.summary, ESConcept == "NA")
x <- filter(mesicloamy, ESConcept == "NA")



frigidalk <- sites.assigned %>%
  filter(SiteGroup == "3: Frigid Alkaline Plains") %>%
  mutate(ESConcept = ifelse(grepl("skeletal", PSC) | MaxFrags > 35, "Foothills 12-14", "Limy Bench"))

f.alk.summary <- select(frigidalk, PrimaryKey, PlotID, ESConcept, SiteGroup, Cluster, 
                        ClusterGroup, ElevationFT, Elevation, Slope, MLRA, SurfGR:Depth,
                        Clay0:PSC, BR:GR)
table(f.alk.summary$ESConcept)
x <- filter(f.alk.summary, ESConcept == "NA")



frigidloam <- sites.assigned %>%
  filter(SiteGroup == "6: Frigid Loamy Plains") %>%
  mutate(ESConcept = ifelse(Slope < 4 & MaxFrags < 15 & SandEst0 < 46 & SandEst15 < 46
                            & SandEst30 < 46, "Swale",
                            ifelse(Slope > 3 & ElevationFT > 8000, "Foothill Loam",
                                   ifelse(ElevationFT < 8400 & SandEst30 > SandEst0, "Loamy", "NA"))))
f.l.summary <- select(frigidloam, PrimaryKey, PlotID, ESConcept, SiteGroup, Cluster, 
                        ClusterGroup, ElevationFT, Elevation, Slope, MLRA, SurfGR:Depth,
                        Clay0:PSC, BR:GR)
table(f.l.summary$ESConcept)
x <- filter(f.l.summary, ESConcept == "NA")



unique(sites.assigned$SiteGroup)
malpais <- sites.assigned %>%
  filter(SiteGroup == "3: Frigid Alkaline Plains" | SiteGroup == "1: Gorge Rim" |
           SiteGroup == "2: Mesic Alkaline Plains" | SiteGroup == "5: Mesic Loamy Plains" |
           SiteGroup == "6: Frigid Loamy Plains") %>%
  filter(Slope < 8 & Elevation < 8000 & Depth < 50)
x <- filter(sites.assigned, BR > 0 & Depth < 51)
x <- filter(esconcepts, PlotID == "Gravelly Loam - 53" | PlotID == "Guadalupe (South) 02" |
              PlotID == "Gravelly Slopes - 34")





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
