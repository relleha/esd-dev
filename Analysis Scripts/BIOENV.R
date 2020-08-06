# Bioenv routine
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Working Tables")

library(vegan)

names(analysis.table)



env <- dplyr::select(analysis.table, AvgPrecip, Slope, Depth, Elevation, Clay0:Clay60)


# BIOENV
bioenv <- bioenv(comm = fg.foliar.dist,  env = env, method = "spearman", metric = "euclidean")
bioenv
