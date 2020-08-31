# Code to sort core methods soil pits by particle class size
# Adapted from the NRCS Keys to Soil Taxonomy

setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")
library(tidyverse)


# Assigning particle size class to each horizon, based on NRCS classes unique
# Plus edits from Colby

particle.size.calc <- read.csv("particle.size.csv")


# As per Colby's edits, will calculate a single PSC for the entire soil profile
# First will multiply the percent clay, sand, and rock values by the horizon thickness for each horizon
# Then sum these values and divide by total soil thickness
# Also, C suggests that I split first on rock, then depth, and don't need to worry about the distinctions
# between fine/very fine, fine-loamy/fine-silty, coarse-loamy/coarse-silty

names(particle.size.calc)

# Keep desired variables
particle.size.calc <- select(particle.size.calc, PrimaryKey, HorizonDepthUpper, HorizonDepthLower, WeightedClay,
                        SandEst, TotalFragments, Depth)

# Calculate horizon thickness
particle.size.calc <- mutate(particle.size.calc, HorizonThickness = HorizonDepthLower - HorizonDepthUpper)

# Multiply clay, sand, rock by horizon thickness
particle.size.calc <- mutate(particle.size.calc, ClayMult = WeightedClay * HorizonThickness,
                        SandMult = SandEst * HorizonThickness,
                        FragMult = TotalFragments * HorizonThickness)

# Sum these values
particle.size.calc <- particle.size.calc %>%
  group_by(PrimaryKey) %>%
  mutate(WeightedClay = (sum(ClayMult))/Depth,
         WeightedSand = (sum(SandMult))/Depth,
         WeightedFrags = (sum(FragMult))/Depth) 

# Round up to whole number
particle.size.calc[13:15] <- round(particle.size.calc[13:15], 0)

# Subset to important variables, and collapse...we want just one value per plot
particle.size.calc <- select(particle.size.calc, PrimaryKey, Depth, WeightedClay:WeightedFrags)
particle.size.calc <- distinct(particle.size.calc)
  
# Assign to particle size classes
particle.size.calc <- particle.size.calc %>%
  mutate(PSC = ifelse(WeightedFrags > 34 & WeightedSand > 40 & WeightedClay < 21, "sandy-skeletal",
                      ifelse(WeightedFrags > 34 & WeightedClay > 34, "clayey-skeletal",
                             ifelse(WeightedFrags > 34 & WeightedClay < 35 & WeightedClay > 20, "loamy-skeletal",
                      ifelse(WeightedFrags < 35 & Depth < 51 & WeightedSand > 40 & WeightedClay < 21, "sandy",
                             ifelse(WeightedFrags < 35 & Depth < 51 & WeightedClay > 34, "clayey",
                                    ifelse(WeightedFrags < 35 & Depth < 51 & WeightedClay < 35 & WeightedClay > 20, "loamy",
                      ifelse(WeightedFrags < 35 & Depth > 50 & WeightedSand > 40 & WeightedClay < 21, "sandy",
                             ifelse(WeightedFrags < 35 & Depth > 50 & WeightedClay > 34 & WeightedClay < 60, "fine",
                                    ifelse(WeightedFrags < 35 & Depth > 50 & WeightedClay > 59, "very-fine",
                                    ifelse(WeightedFrags < 35 & Depth > 50 & WeightedClay < 35 & WeightedClay > 17 & WeightedSand < 15, "fine-silty",
                                           ifelse(WeightedFrags < 35 & Depth > 50 & WeightedClay < 35 & WeightedClay > 17 & WeightedSand > 14, "fine-loamy",
                                           ifelse(WeightedFrags < 35 & Depth > 50 & WeightedClay < 18 & WeightedSand > 15, "coarse-loamy",
                                                  ifelse(WeightedFrags < 35 & Depth > 50 & WeightedClay < 18 & WeightedSand < 15, "coarse-silty", NA))))))))))))))


table(particle.size.calc$PSC)


# Figure out how many NAs there are and why
test <- filter(particle.size.calc, is.na(PSC))
write.csv(test, "psc.test.csv")





















# Subset to plots used in analysis
# particle.size <- soil.data %>%
  #subset(PrimaryKey %in% analysis.table$PrimaryKey) %>%
  #inner_join(soil.depths)

particle.size <- particle.size %>%
  mutate(PSC = ifelse(Depth < 36 & TotalFragments < 36 & WeightedClay < 36, "loamy",
                      ifelse(Depth < 36 & WeightedClay > 35, "clayey",
                             ifelse(TotalFragments > 35 & Texture == "COS" | TotalFragments > 35 & Texture == "S" | TotalFragments > 35 & Texture == "LCOS" | TotalFragments > 35 & Texture == "LS" | TotalFragments > 35 & Texture == "LFS", "sandy-skeletal",
                      ifelse(TotalFragments > 35 & WeightedClay < 35, "loamy-skeletal",
                             ifelse(TotalFragments > 35 & WeightedClay > 34, "clayey-skeletal",
                                    ifelse(TotalFragments < 36 & Texture == "COS" | TotalFragments < 36 & Texture == "S" | TotalFragments < 36 & Texture == "LCOS" | TotalFragments < 36 & Texture == "LS" | TotalFragments < 36 & Texture == "LFS", "sandy",
                                           ifelse(GR_Vol > 14 & WeightedClay < 18, "coarse-loamy",
                                                  ifelse(GR_Vol > 14 & WeightedClay > 17 & WeightedClay < 36, "fine-loamy",
                                                         ifelse(GR_Vol < 15 & WeightedClay < 18, "coarse-silty",
                                                                ifelse(GR_Vol < 15 & WeightedClay > 17 & WeightedClay < 36, "fine-silty",
                                                                       ifelse(WeightedClay > 35 & WeightedClay < 61, "fine",
                                                                              ifelse(WeightedClay > 60, "very-fine", "NA")))))))))))))




# See resulting PSCs
unique(particle.size$PSC)
# How many NAs are there, and why?
temp <- filter(particle.size, PSC == "NA")
# Make sure shallow soil pits were assigned properly
temp <- particle.size %>%
  filter(Depth < 36) %>%
  select(PrimaryKey, HorizonNumber, WeightedClay, TotalFragments, Depth, PSC)
# See header
head(particle.size)


# Need to determine large (> 15%) changes in clay between horizons
particle.size <- particle.size  %>%
  group_by(PrimaryKey) %>%
  mutate(CC = WeightedClay - lag(WeightedClay))

# Find the most common PSC for each soil pit
Mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}
# Assigns "modal" PSC for each soil pit to new variable M (mode)
particle.size$M <- with(particle.size, ave(PSC, PrimaryKey, FUN = Mode))


# Select modal (M) PSC UNLESS there is a change in clay > 15% between horizons, in which the PSC from that horizon
# where there is a > 15% increase in clay in assigned
# First replace NA for horizon 1 with 0 to simplify the change in clay (CC) variable
particle.size$CC[is.na(particle.size$CC)] <- 0

particle.size <- particle.size %>%
  mutate(FinalPSC = ifelse(CC > 14, PSC, M))

# Spot-check 
temp <- select(particle.size, PrimaryKey, HorizonNumber, PSC, M, CC, FinalPSC)
temp <- na.omit(temp)

particle.size <- particle.size %>%
  filter(HorizonNumber == 1 & CC < 15 | CC > 15)

# Now dataframe has plots with one PSC unless there were increases > 15% in clay, in which case it has 2 or more
# Use which.max to select lower depth if plot has more than one PSC
# There needs to be a step added wherein, if there are more than 2 PSCs for a soil pit, lowest horizons are filtered 
# out so that the first high increase in clay horizon is selected
particle.size.final <- particle.size %>%
  group_by(PrimaryKey) %>%
  slice(which.max(HorizonNumber))


# Add PSC manually for one LMF plot, couldn't be categorized because missing fragments by classes
particle.size.final[213, 24] = "fine-loamy"

# Join to analysis.table
pscs <- select(particle.size.final, PrimaryKey, FinalPSC)

analysis.table <- left_join(analysis.table, pscs)

# What textures are represented by each PSC
PSCsums <- particle.size.final %>%
  group_by(FinalPSC, Texture) %>%
  summarize(n = n())
