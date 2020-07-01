# Manually refined functional groups


setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")

library(tidyverse)
library(sf)

lpi.foliar.species <- read.csv("lpi.foliar.species.csv")
lpi.foliar.species <- select(lpi.foliar.species, -X)
fgroup.codes.genera <- read.csv("fgroup.codes.genera.csv")

species2019 <- unique(lpi.foliar.species$Species)
species2019 <- as.data.frame(species2019)
species2019 <- select(species2019, Species = species2019)
species2019 <- left_join(species2019, fgroup.codes.genera)
write.csv(species2019, "species.2019.csv")
# Update in excel with PLANTS USDA and seinet

fgroup.codes.genera.2019plus <- read.csv("fgroup.codes.genera.2019plus.csv")
# Genus level codes (current grouping)
# fgroups.foliar.genera <- merge(lpi.foliar.species, fgroup.codes.genera.2019plus, by = "Species", all = TRUE)
# Just use the sprich.2019 codes instead
fgroups.foliar.genera <- merge(lpi.foliar.species, sprich.codes.2019.full)
# Get rid of 0, keep wide to merge wtih species richness
fgroups.foliar.genera   <- fgroups.foliar.genera %>%
  filter(percent > 0)
fgroups.foliar.genera <- dplyr::select(fgroups.foliar.genera, PrimaryKey, Presence = percent, Group)
# Get rid of NAs (PF, AF, etc)
fgroups.foliar.genera <- na.omit(fgroups.foliar.genera)







# Comnbine with species richness
str(sprich.fakefoliar)
sprich.foliar.comb2019 <- rbind(fgroups.foliar.genera, sprich.fakefoliar)
sprich.foliar.comb2019 <- sprich.foliar.comb2019 %>%
  group_by(PrimaryKey, Group) %>%
  summarize(Percent = sum(Presence))
sprich.foliar.comb2019 <- na.omit(sprich.foliar.comb2019)
# Spread
sprich.foliar.comb2019 <- sprich.foliar.comb2019 %>%
  spread(Group, Percent, fill = 0)
str(sprich.foliar.comb)





























