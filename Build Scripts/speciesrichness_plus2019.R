# Species richness


setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")


library(tidyverse)
library(sf)


# Species richness
# Gather terradat species richness data
library(terradactyl)
library(sf)
sprich.tdat <- gather.species.inventory.terradat(source.dsn)
write.csv(sprich.tdat, "sprich.tdat.csv")
unique(sprich.tdat$PrimaryKey)
sprich.tdat <- select(sprich.tdat, PrimaryKey, Species)
# Subset to study area
study.PK <- read.csv("studyPK.csv")
study.PK <- select(study.PK, PrimaryKey)
sprich.tdat <- subset(sprich.tdat, sprich.tdat$PrimaryKey %in% study.PK$PrimaryKey)
unique(sprich.tdat$PrimaryKey)

# Gather lmf species richness
sprich.lmf <- gather.species.lmf(source.dsn, file.type = "gdb")
write.csv(sprich.lmf, "sprich.lmf.csv")
# Subset to study area
sprich.lmf <- subset(sprich.lmf, sprich.lmf$PrimaryKey %in% study.PK$PrimaryKey)
# Subset to plots and species
sprich.lmf <- dplyr::select(sprich.lmf, PrimaryKey, Species)

# Join tdat and lmf data
sprich <- rbind(sprich.tdat, sprich.lmf)
write.csv(sprich, "sprich.csv")
# Create csv to edit functional groups with, infills from fgroup.codes.genera
names(fgroup.codes.genera.2019plus)
names(sprich)
sprich.codes.2019 <- sprich %>%
  select(Species) %>%
  unique() %>%
  left_join(fgroup.codes.genera.2019plus)
write.csv(sprich.codes.2019, "sprich.codes.2019.csv")
# Read in edited version
sprich.codes.2019.full <- read.csv("sprich.codes.2019.full.csv")

# Update codes in sprich file
sprich <- left_join(sprich, sprich.codes.2019.full)
sprich <- filter(sprich, !is.na(Group))

# Add 'presence' column
sprich$Presence <- 1


# Count how many times each species occurs
sprich.count <- sprich %>%
  group_by(Group) %>%
  summarize(Count = sum(Presence))
# Keep species with count > 2
sprich.count <- filter(sprich.count, Count > 1)
sprich <- sprich %>%
  select(PrimaryKey, Group) %>%
  subset(sprich$Group %in% sprich.count$Group)
# Add a negligble fraction so can be confined with lpi data
sprich.fakefoliar <- sprich
sprich.fakefoliar$Presence <- 0.01

# Remove duplicates
sprich.fakefoliar <- distinct(sprich.fakefoliar)
sprich.wide <- spread(sprich.fakefoliar, Group, Presence, fill = 0)
head(sprich.wide)

write.csv(sprich.wide, "sprich.wide.2019.csv")
