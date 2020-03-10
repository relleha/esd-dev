# Species richness



setwd("C:\\Users\\aheller\\Desktop\\ESDs\\Analysis\\esd-dev\\Working Tables")

library(tidyverse)
library(sf)


# Species richness
# Gather terradat species richness data
library(terradactyl)
library(sf)
source.dsn <-"C://Users//aheller//Desktop//ESDs//GIS/TerrADat_070119.gdb"
sprich.tdat <- gather_species_inventory_terradat(source.dsn)
write.csv(sprich.tdat, "sprich.tdat.csv")
# Subset to study area
study.PK <- read.csv("studyPK.csv")
study.PK <- select(study.PK, PrimaryKey)
str(sprich.tdat)
str(study.PK)
study.PK$PrimaryKey <- as.character(study.PK$PrimarKey)
sprich.tdat$PrimaryKey <- as.factor(sprich.tdat$PrimaryKey)
sprich.tdat <- select(sprich.tdat, PrimaryKey, Species)
sprich.tdat <- subset(sprich.tdat, sprich.tdat$PrimaryKey %in% study.PK$PrimaryKey)
unique(sprich.tdat$PrimaryKey)
# Gather lmf species richness
sprich.lmf <- gather_species_lmf(source.dsn, file_type = "gdb")
write.csv(sprich.lmf, "sprich.lmf.csv")
# Subset to study area
sprich.lmf <- subset(sprich.lmf, sprich.lmf$PrimaryKey %in% study.PK$PrimaryKey)
# Subset to plots and species
sprich.lmf <- dplyr::select(sprich.lmf, PrimaryKey, Species)

# Join tdat and lmf data
sprich <- rbind(sprich.tdat, sprich.lmf)
write.csv(sprich, "sprich.csv")

# Add 'presence' column
sprich$Presence <- 1

# Change to funcitonal groups
sprich.gencodes <- read.csv("sprich.gencodes.csv")
sprich.gencodes <- select(sprich.gencodes, -X)
# Count how many times each species occurs
sprich.count <- sprich %>%
  group_by(Species) %>%
  summarize(Count = sum(Presence))
# Keep species with count > 2
sprich.count <- filter(sprich.count, Count > 1)
write.csv(sprich.count, "sprich.count.csv")
# Cleaned unknowns in excel
sprich.count.clean <- read.csv("sprich.count.clean.csv")
# Joint with gencodes 
sprich.count.gen <- left_join(sprich.count.clean, sprich.gencodes)
write.csv(sprich.count.gen, "sprich.count.gen.csv")
# Update at home, for some reason updated codes didn't save
# Genus level codes
sprich.count.gen.all <- read.csv("sprich.count.gen.all.csv")

# Join sprich data and codes 
sprich <- left_join(sprich, sprich.count.gen.all)
sprich <- dplyr::select(sprich, -Species, -Count)
sprich <- na.omit(sprich)
# Remove duplicates
sprich <- distinct(sprich)
sprich.wide <- spread(sprich, Group, Presence, fill = 0)
head(sprich.wide)

write.csv(sprich.wide, "sprich.wide.csv")
