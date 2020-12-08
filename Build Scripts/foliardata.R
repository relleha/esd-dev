# Converts LPI data to manually defined functional groups

# Set working directory and load packages
setwd("C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables")
library(tidyverse)
library(sf)

# Read in lpi data (from definestudyarea.R)
lpi.foliar.species <- read.csv("lpi.foliar.species.csv")
lpi.foliar.species <- select(lpi.foliar.species, -X)


# Genus level codes, defined from species list in excel
fgroup.codes.genera <- read.csv("fgroup.codes.genera.csv")
fgroups.foliar.genera <- merge(lpi.foliar.species, fgroup.codes.genera, by = "Species", all = TRUE)
unique(fgroup.codes.genera$Group)
# Reduces species/groups from 259 to 102
# Get rid of 0, keep wide to merge with species richness table
fgroups.foliar.genera   <- fgroups.foliar.genera %>%
  filter(percent > 0)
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




