# Building the analysis table

# Assumes terradactyl_definestudyarea, soildata_build, and sitedata_build code has already been run

setwd("C:\\Users\\aheller\\Desktop\\ESDs\\R\\riogrande-esds\\Working Tables")

# Load packages
library(sf)
library(tidyverse)

# Modify and extract soil values 
# Make a copy of soil.data.table to edit
soils.copy <- read.csv("soil.data.table.csv")
soils.copy <- select(soils.copy, -X)


# Create ordinal effervescence classes
soils.copy <- mutate(soils.copy, OrdinalEffervescence = ifelse(Effer == "NE", 1,
                                                               ifelse(Effer == "VS", 2,
                                                                      ifelse(Effer == "SL", 3,
                                                                             ifelse(Effer == "ST", 4, 
                                                                                    ifelse(Effer == "VE", 5, NA))))))
# Rank effervescence classes within each soil pit
soils.copy <- soils.copy[order(soils.copy$PrimaryKey, soils.copy$OrdinalEffervescence), ]
# Create a new dataframe of the horizon with the highest effervescence class for each soil pit
max.eff <- soils.copy %>%
  group_by(PrimaryKey) %>%
  arrange(OrdinalEffervescence) %>%
  slice(which.max(OrdinalEffervescence)) %>%
  select(PrimaryKey, HZUpperMaxEff = HorizonDepthUpper, MaxEff = OrdinalEffervescence)

# Calculate the increase in effervescence within each soil pit
min.eff <- soils.copy %>%
  group_by(PrimaryKey) %>%
  slice(which.min(OrdinalEffervescence)) %>%
  select(PrimaryKey, HZUpperMinEff = HorizonDepthUpper, MinEff = OrdinalEffervescence)
change.eff <- inner_join(min.eff, max.eff)
change.eff <- change.eff %>%
  mutate(EffChange = MaxEff - MinEff)
change.eff <- change.eff[c(1, 6)]

# Extract horizon with greatest fragment content for each soil pit
max.frags <- soils.copy %>%
  group_by(PrimaryKey) %>%
  slice(which.max(TotalFragments)) %>%
  select(PrimaryKey, HZUpperMaxFrags = HorizonDepthUpper, MaxFrags = TotalFragments)

# Surface frags should be joined from func.inds


# Extract horizon with maximum clay for each plot
max.clay <- soils.copy %>%
  select(PrimaryKey, HorizonDepthUpper, ClayEst, PercentClay)
max.clay <- mutate(max.clay, PercentClay = ifelse(is.na(PercentClay), ClayEst, PercentClay))
max.clay <- max.clay %>%
  group_by(PrimaryKey) %>%
  slice(which.max(PercentClay)) %>%
  select(PrimaryKey, HZUpperMaxClay = HorizonDepthUpper, MaxPercentClay = PercentClay)

# Extract percent surface clay for each soil pit
surface.clay <- soils.copy %>%
  filter(HorizonNumber == 1) %>%
  select(PrimaryKey, ClayEst, PercentClay) %>%
  mutate(PercentClay = ifelse(is.na(PercentClay), ClayEst, PercentClay)) %>%
  select(PrimaryKey, SurfacePctClay = PercentClay)


# Extract surface texture
surface.texture <- soils.copy %>%
  filter(HorizonNumber == 1) %>%
  select(PrimaryKey, Texture)



# Extract surface percent sand estimate
surface.sand <- soils.copy %>%
  filter(HorizonNumber == 1) %>%
  select(PrimaryKey, SurfacePctSand = SandEst)

# Extract depth of each soil pit
depth.restrict <- soils.copy %>%
  group_by(PrimaryKey) %>%
  slice(which.max(HorizonDepthLower)) %>%
  select(PrimaryKey, Depth = HorizonDepthLower)

# Color
surface.color <- soils.copy %>%
  filter(HorizonNumber == 1) %>%
  select(PrimaryKey, ESD_Hue:ESD_Color) %>%
  na.omit() %>%
  unite(Color, ESD_Hue:ESD_Chroma, sep = "_") %>%
  spread(ESD_Color, Color) 


# Read in topographic position index values calculated in ArcMap
tpi <- read.csv("tpi81619.csv")

# Build analysis table
analysis.table <- site.data.table %>%
  left_join(surface.clay) %>%
  left_join(surface.sand) %>%
  left_join(surf.frag.type) %>%
  left_join(surface.frags) %>%
  left_join(max.eff) %>%
  left_join(max.frags) %>%
  left_join(max.clay) %>%
  left_join(depth.restrict) %>%
  left_join(change.eff) %>%
  left_join(tpi) %>%
  left_join(surface.color) %>%
  left_join(fgroups.foliar) 


# Transform aspect to northness/eastness
analysis.table$Aspect <- as.numeric(as.character(analysis.table$Aspect))
analysis.table <- analysis.table %>%
  mutate(Northness = cos(Aspect), Eastness = sin(Aspect)) 

# Create classes for slope shape
analysis.table <- mutate(analysis.table, Slope_Shape = ifelse(Slope_Shape == "LC" | Slope_Shape == "CC" | Slope_Shape == "CV" | 
                                                                Slope_Shape == "CL", 1,
                                                              ifelse(Slope_Shape == "VV" | Slope_Shape == "LV" | Slope_Shape == "VL" |
                                                                       Slope_Shape == "VC", 2, 3)))


# Add texture
analysis.table <- left_join(analysis.table, surface.texture)

write.csv(analysis.table, "analysis.table.csv")


# Add species groups with AGCR updated
analysis.table <- select(analysis.table, PrimaryKey:TPI)
analysis.table <- left_join(analysis.table, fgroups.foliar)
write.csv(analysis.table, "analysis.table.increasers.csv")


# Modify for coarse groups 
names(analysis.table)
analysis.table <- select(analysis.table, PrimaryKey:TreatCat)
analysis.table.coarse <- left_join(analysis.table, fgroups.foliar.coarse)
write.csv(analysis.table.coarse, "analysis.table.coarse.csv")

# All species
analysis.table <- select(analysis.table, PrimaryKey:TPI, Northness:Eastness)
analysis.table <- left_join(analysis.table, wide.foliar.species.clean)
write.csv(analysis.table, "analysis.table.fullsp.csv")

# Forbs, SLNs grouped, grassses and woodies by species
analysis.table <- select(analysis.table, PrimaryKey:TPI, Northness:Eastness)
analysis.table <- left_join(analysis.table, fgroups.inter.foliar.wide)
analysis.table <- mutate(analysis.table, SLN = SLN + DESO2)
analysis.table<- mutate(analysis.table, ATCA2 = ATCA2 + ATCA)
analysis.table <- mutate(analysis.table, OPPO = OPUNT + OPPO)
analysis.table <- select(analysis.table, -OPUNT, -ATCA, -DESO2)
write.csv(analysis.table, "analysis.table.inter.csv")


# Genera as groups
names(analysis.table)
analysis.table.gen <- select(analysis.table, PrimaryKey:TempMin, SurfGR:MaxFrags, Depth:Eastness, L, R, S, WL, TL, Gap1, Gap2, 
                             KSat_surf, OM_surf, KSat_5 = ksat_5.15, ID, TreatType:TreatCat, Clay_0cm:BD_60cm)
soilgrids <- read.csv("monplots_OCplus.csv")
soilgrids <- select(soilgrids, PrimaryKey, OC_0cm:OC_30cm)
analysis.table.gen <- left_join(analysis.table.gen, soilgrids)
analysis.table.gen <- left_join(analysis.table.gen, fgroups.foliar.genera)
# Update ARNO4
temp <- filter(analysis.table.gen, Artemisia.arbuscula > 0)
analysis.table.gen[17, 81] <- 20.67
analysis.table.gen[17, 77] <- 0
filter(analysis.table.gen, PlotID == "Stony Loam - 75")
analysis.table.gen[18, 81] <- 3.33
analysis.table.gen[18, 77] <- 0
analysis.table.gen[34, 81] <- 35.33
analysis.table.gen[34, 77] <- 0
temp <- filter(analysis.table.gen, Artemisia.nova > 0)
write.csv(analysis.table.gen, "analysis.table.gen.csv")

# Editing full species analysis table for misidentifications
analysis.table.fullsp <- read.csv("analysis.table.fullsp.csv")
analysis.table.fullsp <- select(analysis.table.fullsp, -X)
str(analysis.table.fullsp)
temp <- filter(analysis.table.fullsp, ARAR8 > 0)
analysis.table.fullsp[]
analysis.table.fullsp <- analysis.table.fullsp %>%
  mutate(ARNO4 = if_else(PrimaryKey == 14062309444970152014-09-01 | PrimaryKey == 14062313375569272014-09-01 | 
                           PrimaryKey == 14071510211854032014-09-01, ARNO4 == ARNO4 + ARAR8, ARNO4 == ARNO4))
temp <- filter(analysis.table.fullsp, ARAR8 > 0)
