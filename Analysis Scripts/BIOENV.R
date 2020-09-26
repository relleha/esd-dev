# Bioenv routine
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Working Tables")

library(vegan)

names(analysis.table)

analysis.table <- left_join(analysis.table, pscs)

env <- dplyr::select(analysis.table, TreatCat, PSC, AvgPrecip, Slope, Depth, Elevation, Clay30, Eff0, Eff15)
str(env)

env$PSC <- as.factor(env$PSC)

# BIOENV
bioenv <- bioenv(comm = fg.foliar.dist,  env = env, method = "spearman", metric = "gower")
bioenv
