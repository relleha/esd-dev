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
sprich.foliar.comb <- rbind(fgroups.foliar.genera, sprich)
temp <- filter(sprich.foliar.comb, PrimaryKey == "1809211349192882018-09-01")
sprich.foliar.comb <- sprich.foliar.comb %>%
  group_by(PrimaryKey, Group) %>%
  summarize(Percent = sum(Presence))
temp2 <- filter(sprich.foliar.comb, PrimaryKey == "1809211349192882018-09-01")
sprich.foliar.comb <- na.omit(sprich.foliar.comb)
# Spread
sprich.foliar.comb <- sprich.foliar.comb %>%
  spread(Group, Percent)
str(sprich.foliar.comb)
# Replace NA with 0
sprich.foliar.comb <- mutate_if(sprich.foliar.comb, is.numeric, ~replace(., is.na(.), 0))




























