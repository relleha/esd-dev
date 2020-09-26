# Code to sort core methods soil pits by particle class size
# Adapted from the NRCS Keys to Soil Taxonomy

library(tidyverse)


# Assigning particle size class to each horizon, based on NRCS classes unique

# Subset to plots used in analysis
# particle.size <- soil.data %>%
  #subset(PrimaryKey %in% analysis.table$PrimaryKey) %>%
  #inner_join(soil.depths)

particle.size <- read.csv("particle.size.csv")

particle.size <- particle.size %>%
  mutate(PSC = ifelse(Depth < 36 & TotalFragments < 36 & PercentClay < 36, "loamy",
                      ifelse(Depth < 36 & PercentClay > 35, "clayey",
                             ifelse(TotalFragments > 35 & Texture == "COS" | TotalFragments > 35 & Texture == "S" | TotalFragments > 35 & Texture == "LCOS" | TotalFragments > 35 & Texture == "LS" | TotalFragments > 35 & Texture == "LFS", "sandy-skeletal",
                      ifelse(TotalFragments > 35 & PercentClay < 35, "loamy-skeletal",
                             ifelse(TotalFragments > 35 & PercentClay > 34, "clayey-skeletal",
                                    ifelse(TotalFragments < 36 & Texture == "COS" | TotalFragments < 36 & Texture == "S" | TotalFragments < 36 & Texture == "LCOS" | TotalFragments < 36 & Texture == "LS" | TotalFragments < 36 & Texture == "LFS", "sandy",
                                           ifelse(GR_Vol > 14 & PercentClay < 18, "coarse-loamy",
                                                  ifelse(GR_Vol > 14 & PercentClay > 17 & PercentClay < 36, "fine-loamy",
                                                         ifelse(GR_Vol < 15 & PercentClay < 18, "coarse-silty",
                                                                ifelse(GR_Vol < 15 & PercentClay > 17 & PercentClay < 36, "fine-silty",
                                                                       ifelse(PercentClay > 35 & PercentClay < 61, "fine",
                                                                              ifelse(PercentClay > 60, "very-fine", "NA")))))))))))))




# See resulting PSCs
unique(particle.size$PSC)
# How many NAs are there, and why?
temp <- filter(particle.size, PSC == "NA")
# Make sure shallow soil pits were assigned properly
temp <- particle.size %>%
  filter(Depth < 36) %>%
  select(PrimaryKey, HorizonNumber, PercentClay, TotalFragments, Depth, PSC)
# See header
head(particle.size)


# Need to determine large (> 15%) changes in clay between horizons
particle.size <- particle.size  %>%
  group_by(PrimaryKey) %>%
  mutate(CC = PercentClay - lag(PercentClay))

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

table(particle.size.final$FinalPSC)

# Join to analysis.table
pscsOG <- select(particle.size.final, PrimaryKey, FinalPSC)

analysis.table <- left_join(analysis.table, pscs)

# What textures are represented by each PSC
PSCsums <- particle.size.final %>%
  group_by(FinalPSC, Texture) %>%
  summarize(n = n())
