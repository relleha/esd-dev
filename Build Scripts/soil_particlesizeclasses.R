# Code to sort core methods soil pits by particle class size
# Adapted from the NRCS Keys to Soil Taxonomy

# First assigning control sections
# 1: 0 - 36
# 2: argillic upper + 50
# 3: 25 - 70
# 4: argillic upper - 70
soils <- soils %>%
  mutate(ControlSection == ifelse(Depth < 36, 1,
                                  ifelse(Depth > 35 & )))