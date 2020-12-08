# Building tables of functional indicators with Terradactyl
# Uses dsn defined by definestudyarea.R

# Set working directory
setwd("C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables")

# Load packages
library(terradactyl)
library(tidyverse)
library(sf)

# Bring in gap from AIM
gap.tdat <- gather_gap_terradat(source.dsn)
gap.tdat <- subset(gap.tdat, gap.tdat$PrimaryKey %in% tdat.study.PK$PrimaryKey)
tdat.lengths <- gap.tdat %>%
  select(PrimaryKey, LineLengthAmount) %>%
  mutate(LineLengthAmount = (LineLengthAmount * 100)) %>%
  distinct()


# Build gap classes
gap.tdat <- gap.tdat %>%
  select(LineKey, PrimaryKey, Gap) %>%
  mutate(Class = ifelse(Gap > 0 & Gap < 25, 1,
                        ifelse(Gap > 24 & Gap < 51, 2,
                               ifelse(Gap > 50 & Gap < 101, 3,
                                      ifelse(Gap > 100 & Gap < 201, 4,
                                             ifelse(Gap > 200, 5, NA)))))) %>%
  na.omit() %>%
  group_by(PrimaryKey, LineKey, Class) %>%
  summarise(Sum = sum(Gap)) %>%
  left_join(tdat.lengths) %>%
  mutate(LinePercent = (Sum/LineLengthAmount)*100) %>%
  ungroup()

gap.sums <- gap.tdat %>%
  group_by(PrimaryKey, Class) %>%
  summarise(PlotPercent = mean(LinePercent))



# Bring in gap from LMF
gap.lmf <- gather_gap(source.dsn, file_type = "gdb", source = "LMF", point_file = "GINTERCEPT")
str(gap.lmf)
gap.lmf <- subset(gap.lmf, gap.lmf$PrimaryKey %in% lmf.study.PK$PrimaryKey)
lmf.lengths <- gap.lmf %>%
  select(PrimaryKey, LineLengthAmount) %>%
  mutate(LineLengthAmount = (LineLengthAmount * 100)) %>%
  distinct()

# Build classes
gap.lmf <- gap.lmf %>%
  select(LineKey, PrimaryKey, Gap) %>%
  mutate(Class = ifelse(Gap > 0 & Gap < 25, 1,
                        ifelse(Gap > 24 & Gap < 51, 2,
                               ifelse(Gap > 50 & Gap < 101, 3,
                                      ifelse(Gap > 100 & Gap < 201, 4,
                                             ifelse(Gap > 200, 5, NA)))))) %>%
  na.omit() %>%
  group_by(PrimaryKey, LineKey, Class) %>%
  summarise(Sum = sum(Gap)) %>%
  left_join(lmf.lengths) %>%
  mutate(LinePercent = (Sum/LineLengthAmount)*100) %>%
  ungroup()


lmf.gap.sums <- gap.lmf %>%
  group_by(PrimaryKey, Class) %>%
  summarise(PlotPercent = mean(LinePercent))

gap.sums <- rbind(gap.sums, lmf.gap.sums)


# Find gaps greater than 100 cm
gap.100.tdat <- gap.tdat %>%
  select(LineKey, PrimaryKey, Gap) %>%
  mutate(Class = ifelse(Gap > 0 & Gap < 101, 1, 2)) %>%
  na.omit() %>%
  group_by(PrimaryKey, LineKey, Class) %>%
  summarise(Sum = sum(Gap)) %>%
  left_join(tdat.lengths) %>%
  mutate(LinePercent = (Sum/LineLengthAmount)*100) %>%
  ungroup()

gap.sums <- gap.100.tdat %>%
  group_by(PrimaryKey, Class) %>%
  summarise(PlotPercent = mean(LinePercent))


gap.100.lmf <- gap.lmf %>%
  select(LineKey, PrimaryKey, Gap) %>%
  mutate(Class = ifelse(Gap > 0 & Gap < 101, 1, 2)) %>%
  na.omit() %>%
  group_by(PrimaryKey, LineKey, Class) %>%
  summarise(Sum = sum(Gap)) %>%
  left_join(tdat.lengths) %>%
  mutate(LinePercent = (Sum/LineLengthAmount)*100) %>%
  ungroup()

lmf.gap.sums <- gap.100.lmf %>%
  group_by(PrimaryKey, Class) %>%
  summarise(PlotPercent = mean(LinePercent))

gap.sums <- rbind(gap.sums, lmf.gap.sums)



# Bring in AIM vegetation heights
tdat.height <- gather_height_terradat(source.dsn)
str(tdat.height)
# Subset to study area
tdat.height <- subset(tdat.height, tdat.height$PrimaryKey %in% analysis.table$PrimaryKey)
# Select desired variables
tdat.height <- dplyr::select(tdat.height, PrimaryKey, Height, Species, type, HeightUOM)
tdat.height$Height <- as.numeric(tdat.height$Height)
tdat.height <- left_join(tdat.height, fgroup.codes.genera)
# Summarize by plot and functional group
tdat.height.means <- tdat.height %>%
  mutate(Height = ifelse(HeightUOM == "in", Height * 2.54, Height)) %>%
  dplyr::select(-HeightUOM) %>%
  filter(type != "lower.herbaceous") %>%
  na.omit() %>%
  group_by(PrimaryKey, Group) %>%
  summarise(Mean = mean(Height))
# Check values
unique(tdat.height.means$PrimaryKey)
# Write to csv
write.csv(tdat.height.means, "tdat.height.means.csv")

# Bring in LMF heights
lmf.height <- gather_height_lmf(source.dsn, file_type = "gdb")
str(lmf.height)
lmf.height <- subset(lmf.height, lmf.height$PrimaryKey %in% analysis.table$PrimaryKey)
lmf.height <- dplyr::select(lmf.height, PrimaryKey, Height, Species, type, UOM)
lmf.height <- left_join(lmf.height, fgroup.codes.genera)
lmf.height.means <- lmf.height %>%
  dplyr::select(-UOM) %>%
  na.omit() %>%
  group_by(PrimaryKey, Group) %>%
  summarise(Mean = mean(Height)) 
# Check values
unique(lmf.height.means$PrimaryKey)
# Write to csv
write.csv(lmf.height.means, "lmf.height.means.csv")

# Join LMF and tdat heights
mean.heights <- rbind(lmf.height.means, tdat.height.means)
write.csv(mean.heights, "mean.heights.csv")
# Spread
mean.heights.wide <- mean.heights %>%
  spread(Group, Mean)
# Replace NA with 0
str(mean.heights.wide)
mean.heights.wide <- mutate_if(mean.heights.wide, is.numeric, ~replace(., is.na(.), 0))



# Alternative height schema, with woody and herbaceous categories rather than functional group
tdat.height <- gather_height_terradat(source.dsn)
str(tdat.height)
# Subset to study area
tdat.height <- subset(tdat.height, tdat.height$PrimaryKey %in% tdat.study.PK$PrimaryKey)
# Select desired variables
tdat.height <- select(tdat.height, PrimaryKey, Height, type, HeightUOM)
tdat.height$Height <- as.numeric(tdat.height$Height)
# Summarize by plot and type
tdat.height$Height <- as.numeric(tdat.height$Height)
tdat.height.means.wh <- tdat.height %>%
  mutate(Height = ifelse(HeightUOM == "in", Height * 2.54, Height)) %>%
  dplyr::select(-HeightUOM) %>%
  filter(type != "lower.herbaceous") %>%
  na.omit() %>%
  group_by(PrimaryKey, type) %>%
  summarise(Mean = mean(Height))
unique(tdat.height.means$PrimaryKey)
# Bring in LMF heights (W/H categories)
lmf.height <- gather_height_lmf(source.dsn, file_type = "gdb")
str(lmf.height)
lmf.height <- subset(lmf.height, lmf.height$PrimaryKey %in% lmf.study.PK$PrimaryKey)
lmf.height <- select(lmf.height, PrimaryKey, Height, type, UOM)
lmf.height.means.wh <- lmf.height %>%
  dplyr::select(-UOM) %>%
  na.omit() %>%
  group_by(PrimaryKey, type) %>%
  summarise(Mean = mean(Height)) 
unique(lmf.height.means$PrimaryKey)

# Join LMF and AIM heights
mean.heights.wh <- rbind(lmf.height.means.wh, tdat.height.means.wh)
# Write to csv
write.csv(mean.heights.wh, "mean.heights.wh.csv")

# Convert to wide table
mean.heights.wh.wide <- mean.heights.wh %>%
  spread(type, Mean, drop = TRUE) 

# Replace NA with 0
str(mean.heights.wh.wide)
mean.heights.wh.wide <- mutate_if(mean.heights.wh.wide, is.numeric, ~replace(., is.na(.), 0))

# Collapse values
mean.heights.wh.wide <- mean.heights.wh.wide %>%
  group_by(PrimaryKey) %>%
  fill(herbaceous, woody) %>%
  fill(herbaceous, woody, .direction = 'up') %>%
  distinct 
mean.heights.wh.wide <- select(mean.heights.wh.wide, -X)


# Gather soil stability from AIM plots
tdat.soilstab <- gather_soil_stability_terradat(source.dsn)
str(tdat.soilstab)
tdat.soilstab <- subset(tdat.soilstab, tdat.soilstab$PrimaryKey %in% tdat.study.PK$PrimaryKey)
tdat.ss.means <- tdat.soilstab %>%
  select(PrimaryKey, Veg, Rating) %>%
  na.omit() %>%
  mutate(Cover = ifelse(Veg == "NC", "N", "Y")) %>%
  group_by(PrimaryKey, Cover) %>%
  summarise(Mean = mean(Rating))
# Gather soil stability from LMF plots
lmf.soilstab <- gather_soil_stability_lmf(source.dsn, file_type = "gdb")
str(lmf.soilstab)
lmf.soilstab <- subset(lmf.soilstab, lmf.soilstab$PrimaryKey %in% lmf.study.PK$PrimaryKey)
lmf.ss.means <- lmf.soilstab %>%
  select(PrimaryKey, Veg, Rating) %>%
  na.omit() %>%
  mutate(Cover = ifelse(Veg == "NC", "N", "Y")) %>%
  group_by(PrimaryKey, Cover) %>%
  summarise(Mean = mean(Rating))
# Vertical join on lmf/aim soil stabilities
ss.means <- rbind(lmf.ss.means, tdat.ss.means)
unique(ss.means$PrimaryKey)


# Gather LPI indicators
# Uses gather_lpi tables from definestudyarea_R
lpi.betweenplant <- pct_cover_between_plant(lpi.tall.study, tall = TRUE, by_year = FALSE, by_line = FALSE)
unique(lpi.betweenplant$indicator)
lpi.betweenplant <- lpi.betweenplant %>%
  group_by(PrimaryKey, indicator) %>%
  summarise(Mean = mean(percent))
unique(lpi.betweenplant$PrimaryKey)

# Join all functional indicators
lpi.betweenplant.w <- spread(lpi.betweenplant, indicator, Mean)
lpi.betweenplant.w <- mutate(lpi.betweenplant.w, L = HL + L)  
lpi.betweenplant.w <- mutate(lpi.betweenplant.w, BC = CY + M + LC)
lpi.betweenplant.w <- mutate(lpi.betweenplant.w, R = R + RF)
lpi.betweenplant.w <- mutate(lpi.betweenplant.w, TL = L + WL + OM)
lpi.betweenplant.w <- select(lpi.betweenplant.w, -HL, -EL, -NL, -CY, -M, -LC, -NL, -OM, -RF)

# Create wide soil stability table
ss.wide <- spread(ss.means, Cover, Mean) %>%
  select(SS_NC = N, SS_C = Y) %>%
  mutate(SS_T = (SS_NC + SS_C)/2) 

# Reformat height table 
mean.heights <- mean.heights %>%
  mutate(Height = "height") %>%
  unite(Height_cm, type, Height, sep = "_") 
mean.heights <- spread(mean.heights, Height_cm, Mean)

# Reformat gap table
gap.w <- spread(gap.sums, Class, PlotPercent)
gap.w <- gap.w %>%
  ungroup() %>%
  mutate_if(is.numeric, ~replace(., is.na(.), 0)) %>%
  select(PrimaryKey, Gap1 = 2, Gap2 = 3)


# Join all functional indicators in single table
func.inds <- lpi.betweenplant.w %>%
  left_join(gap.w, by = "PrimaryKey") %>%
  left_join(ss.wide) %>%
  left_join(gap.w) %>%
  ungroup()
