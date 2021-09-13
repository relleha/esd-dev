# This script will pull data from the LPI method for AIM and LMF plots and
# convert species to user specified functional groups
# It will also pull in gap, soil stability, and species richness data
# This script should be run after definestudyarea.R and relies on definitions established within that script

# Set working directory
# setwd("C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables")
setwd("C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables")

# Install/load
library(tidyverse)

# Set source.dsn
source.dsn <-"D:\\GIS\\TerrADat_070119.gdb"

# Needs terradactyl functions: gather_lpi.R, species.R, pct_cover.R, gather_gap.R, gather.height.R, 
# species_inventory.R, cover.indicators.R, gather_soilstability.R

###### SPECIES RICHNESS
sprich.tdat <- gather_species_inventory_terradat(source.dsn)
sprich.lmf <- gather_species_lmf(source.dsn, file_type = "gdb")
# Reduce variables
sprich.tdat <- select(sprich.tdat, PrimaryKey, Species)
sprich.lmf <- select(sprich.lmf, PrimaryKey, Species)
# Join tables
sprich <- rbind(sprich.tdat, sprich.lmf)
# Subset to study area
sprich <- subset(sprich, sprich$PrimaryKey %in% study.PK$PrimaryKey)
# Add 'presence' column
sprich$Presence <- 1
# Count how many times each species occurs
sprich.count <- sprich %>%
  group_by(Species) %>%
  summarize(Count = sum(Presence))
# Keep species with count > 1
# Save to csv and use to assign functional groups to every species present in study area
sprich.count <- filter(sprich.count, Count > 1)
write.csv(sprich.count, "sprich.count.csv")
# Write to csv so functional groups can be assigned to every species present in study area
# Save to new csv, sprich.gencodes.csv
# Change species codes to functional groups
sprich.gencodes <- read.csv("sprich.gencodes.csv")
sprich.gencodes <- select(sprich.gencodes, -X)
# Join with gencodes 
sprich.fg <- left_join(sprich.count, sprich.gencodes)
# Remove NAs
sprich.fg <- na.omit(sprich.fg)
# Join species richness presence data and functional group codes 
sprich <- left_join(sprich, sprich.fg)
sprich <- select(sprich, -Species, -Count)
# Check for missing data - add functional groups as needed or remove unwanted codes (unknowns or genus level)
missingdatacheck <- sprich[rowSums(is.na(sprich)) > 0, ]
# Remove duplicates 
sprich <- distinct(sprich)
# Reformat as wide table
sprich.wide <- spread(sprich, Group, Presence, fill = 0)
# Save to csv
write.csv(sprich.wide, "sprich.wide.csv")
# Note: this table could be joined to the analysis table and used in ordination and clustering if desired
# As is, this table is kept separately and used as a reference when building modal concepts
# For this dataset, ordination/clustering worked better when based just on foliar cover but it is worth including and testing


###### GATHER LPI DATA
# Gather AIM LPI Data
tdat.lpi.tall <- gather_lpi (source.dsn, file_type="gdb", source = "TerrADat")
# Gather LMF LPI Data
lmf.lpi.tall <- gather_lpi(source.dsn, file_type="gdb", source = "LMF")
# Merge the TerrADat and LMF tall datasets
lpi.tall <- dplyr::full_join(tdat.lpi.tall, lmf.lpi.tall)
# Subset lpi.tall to the study area via PrimaryKeys
lpi.tall.study <- subset(lpi.tall, lpi.tall$PrimaryKey %in% study.PK$PrimaryKey)
# Save to csv
write.csv(lpi.tall.study, "lpi.tall.study.csv")
# Read in species file from csv document
# In NM, this document is used to populate DIMA databases for AIM data collection and 
# provides the proper plant codes based on the USDA PLANTS database, as well as classification
# of noxious plant species as defined by state BLM botanists
species_file <- "C:\\Users\\aheller\\Documents\\Analysis\\ESD-DEV-TOOL\\Tables\\NM_BLM_SpeciesList.csv"
# Gather species
gather.species <- gather_species(species_file, species_growth_habit_code = "GrowthHabitSub",
                                 growth_habit_file = species_file, growth_habit_code = "GrowthHabitCode")
# Create a tall LPI table
lpi.pct.cover <- pct_cover(lpi_tall = lpi.tall.study, tall = TRUE, by_line = FALSE, hit = "any", code)


###### GROUP LPI DATA BY FUNCTIONAL GROUPS
# Filter out LPI hits to exclude indicators other than species
lpi.foliar.species <- lpi.pct.cover
lpi.foliar.species <- subset(lpi.foliar.species, nchar(as.character(lpi.foliar.species$indicator)) >3)
unique(lpi.foliar.species$indicator)
lpi.foliar.species <- select(lpi.foliar.species, PrimaryKey, Species = indicator, percent)
# Merge functional group codes with foliar data
fgroups.foliar <- merge(lpi.foliar.species, sprich.gencodes, by = "Species", all = TRUE)
# Keep only rows where percent > 0
fgroups.foliar <- filter(fgroups.foliar, percent > 0)
# Do all species have a functional group assigned?
missingdatacheck <- fgroups.foliar[rowSums(is.na(fgroups.foliar)) > 0, ]
# Values with NA, with this functional group schema, should be removed (they are unknown species/genus level codes)
fgroups.foliar <- na.omit(fgroups.foliar)
# Get rid of species column
fgroups.foliar <- dplyr::select(fgroups.foliar, -Species)
# Collapse rows where plot and functional group are shared by summing Percent (one value per functional group per plot)
fgroups.foliar <- fgroups.foliar %>%
  group_by(PrimaryKey, Group) %>%
  summarise(Percent = sum(percent))
# Spread to wide table
fgroups.foliar.wide <- spread(fgroups.foliar, Group, Percent)
# Replace NA with 0
fgroups.foliar.wide <- mutate_if(fgroups.foliar.wide, is.numeric, ~replace(., is.na(.), 0))
# Save to csv
write.csv(fgroups.foliar.wide, "fgroups.foliar.wide.csv")


###### TOTAL FOLIAR COVER
total.foliar <- pct_cover_total_foliar(lpi.tall.study, tall = TRUE, by_line = FALSE)
# Spread to wide table
total.foliar.wide <- spread(total.foliar, indicator, percent)
# Save to csv
write.csv(total.foliar.wide, "total.foliar.wide.csv")


###### GATHER ADDITIONAL LPI INDICATORS
# Pull percent bare soil for each plot from LPI 
bare.soil <- pct_cover_bare_soil(lpi.tall.study, tall = TRUE, by_line = FALSE)
# Create wide table
bare.soil <- spread(bare.soil, indicator, percent)

# Pull percent litter from LPI
litter <- pct_cover_litter(lpi.tall.study, tall = TRUE, by_line = FALSE)
# Create wide table
litter <- spread(litter, indicator, percent)
# LMF herbaceous litter is labeled as HL, AIM is labeled as L
# Combine variables
litter <- litter %>%
  mutate(L = ifelse(L == 0, HL, L)) %>% 
  select(-HL)

# Other ground cover variables
groundcover <- pct_cover_all_ground(lpi.tall.study, tall = TRUE, by_line = FALSE)
# Spread to wide table 
groundcover <- spread(groundcover, indicator, percent)
C# Choose indicators to keep
# Don't pull bare soil from this table; this S indicator is providing a value for bare soil whether or not 
# plant cover was present
# LMF uses code RF for rock fragments; AIM uses R; combine
groundcover <- select(groundcover, PrimaryKey, BR, R, RF, BY, CB, GR, ST)
groundcover <- groundcover %>%
  mutate(R = ifelse(R == 0, RF, R)) %>%
  select(-RF)
# Optional: cover table of moss, lichen crusts, cyanobacterial crusts (any hit)
soilcrusts <- select(groundcover, PrimaryKey, CY, LC, M)
write.csv(soilcrusts, "soilcrusts.csv")
# Join cover indicators
lpi.indicators <- bare.soil %>%
  left_join(litter) %>%
  left_join(groundcover)
# Save to csv
write.csv(lpi.indicators.wide, "lpi.indicators.csv")


###### PULL IN GAP DATA
# Extract gap data
gap.tdat <- gather_gap_terradat(source.dsn)
gap.lmf <- gather_gap(source.dsn, file_type = "gdb", source = "LMF", point_file = "GINTERCEPT")
# Subset to study area
gap.tdat <- subset(gap.tdat, gap.tdat$PrimaryKey %in% tdat.study.PK$PrimaryKey)
gap.lmf <- subset(gap.lmf, gap.lmf$PrimaryKey %in% lmf.study.PK$PrimaryKey)
# Get line lengths
tdat.lengths <- gap.tdat %>%
  select(PrimaryKey, LineLengthAmount) %>%
  mutate(LineLengthAmount = (LineLengthAmount * 100)) %>%
  distinct()
lmf.lengths <- gap.lmf %>%
  select(PrimaryKey, LineLengthAmount) %>%
  mutate(LineLengthAmount = (LineLengthAmount * 100)) %>%
  distinct()
# Summarize data with two gap classes
# 1 = gaps < 100 cm
# 2 = gaps > 100 cm
gap.100.tdat <- gap.tdat %>%
  select(LineKey, PrimaryKey, Gap) %>%
  mutate(Class = ifelse(Gap > 0 & Gap < 101, 1, 2)) %>%
  na.omit() %>%
  group_by(PrimaryKey, LineKey, Class) %>%
  summarise(Sum = sum(Gap)) %>%
  left_join(tdat.lengths) %>%
  mutate(LinePercent = (Sum/LineLengthAmount)*100) %>%
  ungroup()
tdat.gap.sums <- gap.100.tdat %>%
  group_by(PrimaryKey, Class) %>%
  summarise(PlotPercent = mean(LinePercent))
gap.100.lmf <- gap.lmf %>%
  select(LineKey, PrimaryKey, Gap) %>%
  mutate(Class = ifelse(Gap > 0 & Gap < 101, 1, 2)) %>%
  na.omit() %>%
  group_by(PrimaryKey, LineKey, Class) %>%
  summarise(Sum = sum(Gap)) %>%
  left_join(lmf.lengths) %>%
  mutate(LinePercent = (Sum/LineLengthAmount)*100) %>%
  ungroup()
lmf.gap.sums <- gap.100.lmf %>%
  group_by(PrimaryKey, Class) %>%
  summarise(PlotPercent = mean(LinePercent))
# Combine AIM and LMF gaps
gap.sums <- rbind(tdat.gap.sums, lmf.gap.sums)
# Convert to wide table with one row per plot
gap.wide <- spread(gap.sums, Class, PlotPercent)
gap.wide <- gap.wide %>%
  ungroup() %>%
  mutate_if(is.numeric, ~replace(., is.na(.), 0)) %>%
  select(PrimaryKey, Gap1 = 2, Gap2 = 3)
# Write csv
write.csv(gap.wide, "gap.wide.csv")


###### VEGETATION HEIGHTS
# Bring in AIM vegetation heights and classify as woody and herbaceous
tdat.height <- gather_height_terradat(source.dsn)
lmf.height <- gather_height_lmf(source.dsn, file_type = "gdb")
# Subset to study area
tdat.height <- subset(tdat.height, tdat.height$PrimaryKey %in% tdat.study.PK$PrimaryKey)
lmf.height <- subset(lmf.height, lmf.height$PrimaryKey %in% lmf.study.PK$PrimaryKey)
# Select desired variables
tdat.height <- select(tdat.height, PrimaryKey, Height, type, HeightUOM)
lmf.height <- select(lmf.height, PrimaryKey, Height, type, HeightUOM)
# Combine into a single dataframe
heights <- rbind(tdat.height, lmf.height)
# Summarize by plot and type
# Heights may be listed in both inches and cm and need to be converted
# Also, height imports as character type
unique(heights$HeightUOM)
str(heights)
heights$Height <- as.numeric(heights$Height)
mean.heights <- heights %>%
  mutate(Height = ifelse(HeightUOM == "in", Height * 2.54, Height)) %>%
  dplyr::select(-HeightUOM) %>%
  filter(type != "lower.herbaceous") %>%
  na.omit() %>%
  group_by(PrimaryKey, type) %>%
  summarise(Mean = mean(Height))
# Convert to wide table and rename variables
wide.heights <- mean.heights %>%
  spread(type, Mean, drop = TRUE) %>%
  select(PrimaryKey, HerbHeight = herbaceous, WoodyHeight = woody)
# Write to csv
write.csv(wide.heights, "wide.heights.csv")


###### GATHER SOIL STABILITY
tdat.soilstab <- gather_soil_stability_terradat(source.dsn)
lmf.soilstab <- gather_soil_stability_lmf(source.dsn, file_type = "gdb")
# Subset to study area
tdat.soilstab <- subset(tdat.soilstab, tdat.soilstab$PrimaryKey %in% tdat.study.PK$PrimaryKey)
lmf.soilstab <- subset(lmf.soilstab, lmf.soilstab$PrimaryKey %in% lmf.study.PK$PrimaryKey)
# Join datasets
tdat.soilstab <- select(tdat.soilstab, PrimaryKey, Veg, Rating)
lmf.soilstab <- select(lmf.soilstab, PrimaryKey, Veg, Rating)
soil.stab <- rbind(tdat.soilstab, lmf.soilstab)
# Get mean soil stability ratings by covered/not covered
ss.means <- soil.stab %>%
  na.omit() %>%
  mutate(Cover = ifelse(Veg == "NC", "NC", "C")) %>%
  group_by(PrimaryKey, Cover) %>%
  summarise(Mean = mean(Rating))
# Create wide soil stability table, rename variables, calculate total SS
ss.wide <- spread(ss.means, Cover, Mean) %>%
  select(SS_NC = NC, SS_C = C) %>%
  mutate(SS_T = (SS_NC + SS_C)/2) 
# Save table
write.csv(ss.wide, "ss.wide.csv")


###### JOIN ALL COVER INDICATORS INTO SINGLE TABLE
cover.indicators <- fgroups.foliar.wide %>%
  left_join(lpi.indicators) %>%
  left_join(total.foliar.wide) %>%
  left_join(gap.wide) %>%
  left_join(wide.heights) %>%
  left_join(ss.wide)
# Save to csv
write.csv(cover.indicators, "cover.indicators.csv")
  


