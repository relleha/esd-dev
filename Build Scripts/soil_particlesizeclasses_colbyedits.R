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
  
# Assign to particle size classes
particle.size.calc <- particle.size.calc %>%
  mutate(PSC = ifelse(WeightedFrags > 34 & WeightedSand > 44 & WeightedClay < 21, "sandy-skeletal",
                      ifelse(WeightedFrags > 34 & WeightedClay > 34, "clayey-skeletal",
                             ifelse(WeightedFrags > 34 & WeightedClay < 35, "loamy-skeletal",
                      ifelse(WeightedFrags < 35 & Depth < 51 & WeightedSand > 44 & WeightedClay < 21, "sandy",
                             ifelse(WeightedFrags < 35 & Depth < 51 & WeightedClay > 34, "clayey",
                                    ifelse(WeightedFrags < 35 & Depth < 51 & WeightedClay < 35, "loamy",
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




# Join to analysis.table
pscs <- select(particle.size.calc, PrimaryKey, PSC)

analysis.table <- left_join(analysis.table, pscs)
# Remove row for LMF table missing values
analysis.table <- na.omit(analysis.table)

# Write to table
write.csv(particle.size.calc, "pscs.csv")
