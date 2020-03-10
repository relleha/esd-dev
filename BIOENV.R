# Bioenv routine

setwd("C:\\Users\\aheller\\Desktop\\ESDs\\Analysis\\esd-dev\\Working Tables")
# 
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Working Tables")

library(vegan)

names(analysis.table)
tci <- read.csv("tci.csv")
tci <- subset(tci, tci$PrimaryKey %in% analysis.table$PrimaryKey)
analysis.table <- inner_join(analysis.table, tci)
env <- dplyr::select(analysis.table, AvgPrecip, Slope, Depth, Elevation, MaxEff, HZUpperMaxEff, 
              SurfacePctClay, R, PH_30cm, OC_5cm,
              TimeSince, MaxFrags, TCI)

# BIOENV
bioenv <- bioenv(fg.foliar.dist, env, method = "spearman",  metric = "gower")
bioenv
