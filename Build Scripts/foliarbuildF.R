# This script will pull foliar data from the LPI method for AIM and LMF plots and
# convert species to user specified functional groups
# This script should be run after definestudyarea.R and relies on definitions established within that script

# Set working directory
# setwd("C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables")
setwd("C:\\Users\\aheller\\Documents\\Analysis\\ESD-DEV-TOOL\\Tables")

# Install/load
library(devtools)
library(tidyverse)
library(sf)

###### GATHER LPI DATA
# Gather AIM LPI Data
tdat.lpi.tall <- gather_lpi (source.dsn, file_type="gdb", source = "TerrADat")
# Gather LMF LPI Data
lmf.lpi.tall <- gather_lpi(source.dsn, file_type="gdb", source = "LMF")
# Merge the TerrADat and LMF tall datasets
lpi.tall <- dplyr::full_join(tdat.lpi.tall, lmf.lpi.tall)
# Subset lpi.tall to the study area via PrimaryKeys
lpi.tall.study <- subset(lpi.tall, lpi.tall$PrimaryKey %in% study.PK$PrimaryKey)
# Read in species file from csv document
# In NM, this document is used to populate DIMA databases for AIM data collection and 
# provides the proper plant codes based on the USDA PLANTS database, as well as classification
# of noxious plant species as defined by state BLM botanists
species_file <- "C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables\\NM_BLM_SpeciesList.csv"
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
# Read in functional group csv
# This was developed manually by opening the lpi.foliar.species.csv and assigning each species to its desired funcitonal group
fgroup.codes.genera <- read.csv("fgroup.codes.genera.csv")
# Merge functional group codes with foliar data
fgroups.foliar.genera <- merge(lpi.foliar.species, fgroup.codes.genera, by = "Species", all = TRUE)
# Reduces species/groups from 259 to 102
# Keep only rows where percent > 0
fgroups.foliar.genera <- filter(fgroups.foliar.genera, percent > 0)




fgroups.foliar.genera <- dplyr::select(fgroups.foliar.genera, PrimaryKey, Presence = percent, Group)
sprich.foliar.comb <- rbind(fgroups.foliar.genera, sprich)
sprich.foliar.comb <- sprich.foliar.comb %>%
  group_by(PrimaryKey, Group) %>%
  summarize(Percent = sum(Presence))
sprich.foliar.comb <- na.omit(sprich.foliar.comb)
# Spread to wide table
sprich.foliar.comb <- sprich.foliar.comb %>%
  spread(Group, Percent)
str(sprich.foliar.comb)
# Replace NA with 0
sprich.foliar.comb <- mutate_if(sprich.foliar.comb, is.numeric, ~replace(., is.na(.), 0))






# Load full species list 
species.study <- lpi.foliar.species$Species
species.study <- unique(species.study)
# 294 unique species
species.study <- data.frame ("SpeciesCode" = species.study)
species.study <- arrange(species.study, SpeciesCode)

# Write species.study to csv and manually add functional group codes
write.csv(species.study, "species.study.csv")

# Import edited list
fgroup.codes <- read.csv("fgroup.codes.csv")
names(fgroup.codes)[names(fgroup.codes)=="SpeciesCode"] <- "Species"

# Join edited codes with lpi.foliar.species
fgroups.foliar <- merge(lpi.foliar.species, fgroup.codes, by = "Species", all = TRUE)

# Convert from long to wide, drop 0s, summarize
fgroups.foliar  <- fgroups.foliar %>%
  filter(percent > 0) %>%
  spread(Group, percent) %>%
  group_by(PrimaryKey) %>%
  summarise_at(vars(ABCO:Yucca), sum, na.rm = TRUE)


write.csv(fgroups.foliar, "fgroups.foliar.csv")





