# Bioenv routine
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Working Tables")

library(vegan)

names(analysis.table)



env <- dplyr::select(analysis.table, AvgPrecip, Slope, Depth, Elevation, Clay30, Eff30, MaxEff, HZUpperMaxEff, Frags30,
                     FinalPSC, TreatCat)

str(env)
env$FinalPSC <- as.factor(env$FinalPSC)

# BIOENV
bioenv <- bioenv(comm = fg.foliar.dist,  env = env, method = "spearman", metric = "gower")
bioenv
