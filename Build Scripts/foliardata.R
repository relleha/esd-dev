# Manually refined functional groups


setwd("C:\\Users\\aheller\\Desktop\\ESDs\\Analysis\\esd-dev\\Working Tables")

library(tidyverse)
library(sf)

lpi.foliar.species <- read.csv("lpi.foliar.species.csv")
lpi.foliar.species <- select(lpi.foliar.species, -X)


# Total Foliar
# Spread
totalfoliar <- lpi.foliar.species %>%
  spread(Species, percent) %>%
  mutate(TF = rowSums(.[2:367]))
# Works but some sum to greater than 100? 


# Genus level codes (current grouping)
fgroup.codes.genera <- read.csv("fgroup.codes.genera.csv")
fgroups.foliar.genera <- merge(lpi.foliar.species, fgroup.codes.genera, by = "Species", all = TRUE)
unique(fgroup.codes.genera$Group)
# Reduces from 259 to 102
# Get rid of 0, keep wide to merge wtih species richness
fgroups.foliar.genera   <- fgroups.foliar.genera %>%
  filter(percent > 0)
fgroups.foliar.genera <- dplyr::select(fgroups.foliar.genera, PrimaryKey, Presence = percent, Group)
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


# Repeat with fgroup codes to identify increasers
# Import edited list
fgroup.codes.increasers <- read.csv("fgroup.codes.increasers.csv")
names(fgroup.codes.increasers)[names(fgroup.codes.increasers)=="SpeciesCode"] <- "Species"

# Join edited codes with lpi.foliar.species
fgroups.foliar.increasers <- merge(lpi.foliar.species, fgroup.codes.increasers, by = "Species", all = TRUE)

# Convert from long to wide, drop 0s, summarize
fgroups.foliar.increasers   <- fgroups.foliar.increasers %>%
  filter(percent > 0) %>%
  spread(Group, percent) %>%
  group_by(PrimaryKey) %>%
  summarise_at(vars(ABCO:Yucca), sum, na.rm = TRUE)


write.csv(fgroups.foliar, "fgroups.foliar.increasers.csv")































# Repeat with coarse fgroup codes
# Import edited list
fgroup.codes.coarse <- read.csv("fgroup.codes.coarse.csv")
names(fgroup.codes.coarse)[names(fgroup.codes.coarse)=="SpeciesCode"] <- "Species"

# Join edited codes with lpi.foliar.species
fgroups.foliar.coarse <- merge(lpi.foliar.species, fgroup.codes.coarse, by = "Species", all = TRUE)

unique(fgroup.codes.coarse$Group)
# Convert from long to wide, drop 0s, summarize
fgroups.foliar.coarse   <- fgroups.foliar.coarse %>%
  filter(percent > 0) %>%
  spread(Group, percent) %>%
  group_by(PrimaryKey) %>%
  summarise_at(vars(C3B:Tree), sum, na.rm = TRUE)


write.csv(fgroups.foliar.coarse, "fgroups.foliar.coarse.csv")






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































# Reduces from 259 to 102
# Convert long to wide, drop 0s, summarize
fgroups.foliar.genera   <- fgroups.foliar.genera %>%
  filter(percent > 0) %>%
  spread(Group, percent) %>%
  group_by(PrimaryKey) %>%
  summarise_at(vars(Abies:Yucca), sum, na.rm = TRUE)









# Rename synonyms and remove unknown codes
nmspecies.study <- subset(nmspecies, nmspecies$SpeciesCode %in% sprich.study$Species)
write.csv(nmspecies.study, "NM_BLM_SpeciesList_StudyArea.csv")
nmspecies.study$SpeciesCode <- as.character(nmspecies.study$SpeciesCode)
nmspecies.study$synonymOf <- as.character(nmspecies.study$synonymOf)
synonyms <- nmspecies.study %>%
  filter(SpeciesCode != synonymOf)



# Synonym replacement causes duplicate rows
sprich <- distinct(sprich)

# Reshape to site x species
sprich <- spread(sprich, key = Species, value = Presence, fill = 0)




# Eliminate species present in less than 1% of plots (or rename codes if incorrect)
unique(sprich$PrimaryKey) #434 primarykeys
(434*1)/100 # 4.34 plots = 1%

oneper <- function(x){
  if(is.numeric(x)){
    sum(x) > 2
  } else {
    TRUE
  }
}


sprich <- sprich[, sapply(sprich, oneper)]



sprich <- select(sprich, -ARIST, -ASTRA, -BRASS2, -CASTI2, -CHRYS9, -CRYPT, -ERIGE2, -ERIOG, -KRAR, -OPUNT, -OXYTR, -PENST)


sprich.count <- select(sprich, -PrimaryKey)
colSums(sprich.count, na.rm = FALSE)







# Clean foliar cover by species
foliar.species.clean <- lpi.foliar.species
foliar.species.clean$Species <- as.character(foliar.species.clean$Species)
foliar.species.clean <- foliar.species.clean %>%
  filter(!grepl("AF", Species)) %>%
  filter(!grepl("PF", Species)) %>%
  filter(!grepl("PG", Species)) %>%
  filter(!grepl("SH", Species)) %>%
  filter(!grepl("SU", Species)) %>%
  mutate(Species = ifelse(Species == "BADI", "AMDI5",
                          ifelse(Species == "ESVIV", "COVI9",
                                 ifelse(Species == "ARFEF", "BOFE",
                                        ifelse(Species == "ARDR", "BOST4",
                                               ifelse(Species == "MABI", "DIBI8",
                                                      ifelse(Species == "MACA2" | Species == "MACAA2", "DICA18",
                                                             ifelse(Species == "PASM", "ELSM3",
                                                                    ifelse(Species == "ERCA28", "ERITRA",
                                                                           ifelse(Species == "SCLI12", "HELI6",
                                                                                  ifelse(Species == "BASC5", "KOSC",
                                                                                         ifelse(Species == "CADR", "LEDR",
                                                                                                ifelse(Species == "OPMAM3", "OPTO3",
                                                                                                       ifelse(Species == "LEIN3", "PHYINT",
                                                                                                              ifelse(Species == "PIPO" | Species == "PIPOS", "PINSCO",
                                                                                                                     ifelse(Species == "PIMI", "PIMI7",
                                                                                                                            ifelse(Species == "ARAN7", "POAN7",
                                                                                                                                   ifelse(Species == "PSTAC", "PSVI",
                                                                                                                                          ifelse(Species == "RUSAD", "RUCA8",
                                                                                                                                                 ifelse(Species == "MAGRA10", "XANGRA",
                                                                                                                                                        ifelse(Species == "YUHAN", "YUNE4",
                                                                                                                                                               ifelse(Species == "MAPI", "XASP",
                                                                                                                                                                      ifelse(Species == "BOHI2", "BOGR2",
                                                                                                                                                                             ifelse(Species == "PABU", "PIMI7",
                                                                                                                                                                                    ifelse(Species == "ERJAJ", "ERJA",
                                                                                                                                                                                           ifelse(Species == "ARTRV" | Species == "ARTRW8", "ARTR2",
                                                                                                                                                                                                  ifelse(Species == "ATCA", "ATCA2", Species)))))))))))))))))))))))))))



# Save as long table
write.csv(foliar.species.clean, "long.foliar.species.clean.csv")

# Spread
wide.foliar.species.clean <- foliar.species.clean %>%
  group_by(PrimaryKey, Species) %>%
  summarise(sum_percent = sum(percent))
wide.foliar.species.clean <- filter(wide.foliar.species.clean, sum_percent != 0)
wide.foliar.species.clean <- spread(wide.foliar.species.clean, key = Species, value = sum_percent, fill = 0)

write.csv(wide.foliar.species.clean, "wide.foliar.species.clean.csv")




# Intermediate functional groups
fgroups <- read.csv("fgroup.codes.csv", stringsAsFactors = FALSE)
unique(fgroups$Group)
fgroups.inter <- fgroups %>%
  mutate(Group2 = ifelse(Group == "SLN", "SLN",
                         ifelse(Group == "INV" | Group == "Nox", "Nox",
                                ifelse(Group == "BigSage", "Bigsage",
                                       ifelse(Group == "Sedge", "Sedge",
                                              ifelse(Group == "Oak", "Oak",
                                                     ifelse(Group == "PForb", "PForb", SpeciesCode)))))))
fgroups.inter <- select(fgroups.inter, -Group)
fgroups.inter <- select(fgroups.inter, Species = SpeciesCode, Group = Group2)
fgroups.inter.foliar.wide <- merge(lpi.foliar.species, fgroups.inter, by = "Species", all = TRUE)
fgroups.inter.foliar.wide <- fgroups.inter.foliar.wide %>%
  filter(percent > 0) %>%
  spread(Group, percent) %>%
  group_by(PrimaryKey) %>%
  summarise_at(vars(ABCO:YUHA), sum, na.rm = TRUE)
names(fgroups.inter.foliar.wide)
# Join species as needed
fgroups.inter.foliar.wide <- fgroups.inter.foliar.wide %>%
  mutate(MUTO2 = MUTO + MUTO2) %>%
  mutate(PIMI7 = PABU + PIMI + PIMI7) %>%
  mutate(PIPO = PINSCO + PIPO) %>%
  mutate(BOGR2 = BOGR2 + BOHI2) %>%
  mutate(ELSM3 = ELSM3 + PASM) %>%
  select(-SH00, -SH01, -MUTO, -PABU, -PIMI, -PINSCO, -BOHI2, -PASM)
write.csv(fgroups.inter.foliar.wide, "fgroups.inter.foliar.wide.csv")
