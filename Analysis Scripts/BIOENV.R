# Bioenv routine
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Working Tables")

library(vegan)

names(analysis.table)



env <- dplyr::select(analysis.table, AvgPrecip, Slope, Depth, Elevation, Clay30, Clay15, Eff0, Eff15,
                     Frags15, Frags30, PSC, TreatType, TreatCat, TimeSince)
str(env)
env$PSC <- as.factor(env$PSC)

# BIOENV
bioenv <- bioenv(comm = fg.foliar.dist,  env = env, method = "spearman", metric = "gower")
bioenv
