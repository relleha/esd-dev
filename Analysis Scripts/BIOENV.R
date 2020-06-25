# Bioenv routine

setwd("C:\\Users\\aheller\\Desktop\\ESDs\\Analysis\\esd-dev\\Working Tables")
# 
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Working Tables")

library(vegan)

names(analysis.table)
env <- dplyr::select(analysis.table, AvgPrecip, Slope, Depth, Elevation, SandEst30, Clay30, Texture0:Texture60, Eff0,
                     PH_0cm, PH_30cm)


# BIOENV
bioenv <- bioenv(comm = fg.foliar.dist,  env = env, method = "spearman", metric = "euclidean")
bioenv
