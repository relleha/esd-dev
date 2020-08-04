# Code to sort core methods soil pits by particle class size
# Adapted from the NRCS Keys to Soil Taxonomy

library(tidyverse)


# Assigning particle size class to each horizon, based on NRCS classes (from my notes)
unique(soil.data$Texture)

particle.size <- soil.data %>%
  mutate(PSC = ifelse(TotalFragments > 35 & Texture == "COS" | TotalFragments > 35 & Texture == "S" | TotalFragments > 35 & Texture == "LCOS" | TotalFragments > 35 & Texture == "LS" | TotalFragments > 35 & Texture == "LFS", "sandy-skeletal",
                      ifelse(TotalFragments > 35 & PercentClay < 35, "loamy-skeletal",
                             ifelse(TotalFragments > 35 & PercentClay > 34, "clayey-skeletal",
                                    ifelse(TotalFragments < 36 & Texture == "COS" | TotalFragments < 36 & Texture == "S" | TotalFragments < 36 & Texture == "LCOS" | TotalFragments < 36 & Texture == "LS" | TotalFragments < 36 & Texture == "LFS", "sandy",
                                           ifelse(GR_Vol > 14 & PercentClay < 18, "coarse-loamy",
                                                  ifelse(GR_Vol > 14 & PercentClay > 17 & PercentClay < 36, "fine-loamy",
                                                         ifelse(GR_Vol < 15 & PercentClay < 18, "coarse-silty",
                                                                ifelse(GR_Vol < 15 & PercentClay > 17 & PercentClay < 36, "fine-silty",
                                                                       ifelse(PercentClay > 35 & PercentClay < 61, "fine",
                                                                              ifelse(PercentClay > 60, "very-fine", "NA")))))))))))





unique(particle.size$PSC)

temp <- filter(particle.size, PSC == "NA")

# Find most common by pit
Mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

particle.size$M <- with(particle.size, ave(PSC, PrimaryKey, FUN = Mode))

PSC <- select(particle.size, PrimaryKey, HorizonNumber, PSC, M)

# Need to determine large changes in clay
particle.size <- particle.size  %>%
  group_by(PrimaryKey) %>%
  mutate(CC = PercentClay - lag(PercentClay))

# Select modal (M) PSC unless change in clay > 15, in which case assign PSC from that horizon
particle.size <- particle.size %>%
  mutate(FinalPSC = ifelse(CC > 14, PSC, M))

temp <- select(particle.size, PrimaryKey, HorizonNumber, FinalPSC)
temp <- na.omit(temp)

claychange <- temp %>%
  filter(CC > 14) %>%
  slice(which.min(HorizonNumber))



# Want to collapse to single PSC for each PrimaryKey, than join with soil.data table and determine whether any need modifications based on depth or drastic clay change
PSC <- PSC %>%
  select(PrimaryKey, FinalPSC) %>%
  group_by(PrimaryKey) %>%
  summarise_each(funs(first(na.omit(.))))

PSCsums <- as.data.frame(table(PSC$M))

analysis.table <- left_join(analysis.table, PSC)

PSCsums <- as.data.frame(table(analysis.table$M))
# The above works but hasn't yet accounted for whether there are substantial increases in clay, which might change final assignment







# First assigning control sections
# 1: 0 - 36
# 2: argillic upper + 50
# 3: 25 - 70
# 4: argillic upper - 70
soils <- soils %>%
  mutate(ControlSection == ifelse(Depth < 36, 1,
                                  ifelse(Depth > 35 & )))