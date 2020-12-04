# Code to sort core methods soil pits by particle class size
# Adapted from the NRCS Keys to Soil Taxonomy

setwd("C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables")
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
particle.size.calc <- select(particle.size.calc, PrimaryKey, HorizonDepthUpper, HorizonDepthLower, PercentClay,
                        SandEst, TotalFragments, Depth)

# Add LMF frag value for third horizon in plot missing data
particle.size.calc[750, 6] = 50


# Calculate horizon thickness
particle.size.calc <- mutate(particle.size.calc, HorizonThickness = HorizonDepthLower - HorizonDepthUpper)

# Multiply clay, sand, rock by horizon thickness
particle.size.calc <- mutate(particle.size.calc, ClayMult = PercentClay * HorizonThickness,
                        SandMult = SandEst * HorizonThickness,
                        FragMult = TotalFragments * HorizonThickness)

# Sum these values
particle.size.calc <- particle.size.calc %>%
  group_by(PrimaryKey) %>%
  mutate(WeightedClay = (sum(ClayMult))/Depth,
         WeightedSand = (sum(SandMult))/Depth,
         WeightedFrags = (sum(FragMult))/Depth) 

# Round up to whole number
particle.size.calc[12:14] <- round(particle.size.calc[12:14], 0)

# Subset to important variables, and collapse...we want just one value per plot
particle.size.calc <- select(particle.size.calc, PrimaryKey, Depth, WeightedClay:WeightedFrags)
particle.size.calc <- distinct(particle.size.calc)


# Playing again, 12/3/20
particle.size.calc <- particle.size.calc %>%
  mutate(PSCn = ifelse(WeightedFrags > 34, "Skeletal", "No"))
skeletals <- particle.size.calc %>%
  filter(PSCn == "Skeletal") %>%
  mutate(PSCn = ifelse(WeightedClay > 34, "Clayey-skeletal",
                     ifelse(WeightedSand > 44 & WeightedClay < 21, "Sandy-skeletal", "Loamy-skeletal")))

nonskels.shal <- particle.size.calc %>%
  filter(PSCn == "No" & Depth < 51) %>%
  mutate(PSCn = ifelse(WeightedClay > 34, "Clayey-shal",
                        ifelse(WeightedSand > 44, "Sandy-shal", "Loamy-shal")))

nonskels.deep <- particle.size.calc %>%
  filter(PSCn == "No" & Depth > 51) %>%
  mutate(PSCn = ifelse(WeightedSand > 44, "Sandy",
                       ifelse(WeightedClay > 34, "Fine",
                              ifelse(WeightedClay > 59, "Very-fine",
                              ifelse(WeightedClay > 17 & WeightedClay < 35, "Loamy",
                                     ifelse(WeightedClay < 18 & WeightedSand > 40, "Coarse-Loamy", "NA"))))))
temp <- filter(nonskels.deep, PSCn == "NA")

# Now need to rbind
PSCn <- rbind(nonskels.deep, nonskels.shal, skeletals)

# Write to table
write.csv(PSCn, "pscn.12320.csv")

# Join with sites.assigned
sites.assigned <- left_join(sites.assigned, PSCn)

# Writecsv
write.csv(sites.assigned, "sites.assigned.12320.csv")

