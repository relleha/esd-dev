# Terradactyl for AIM and LMF
# 06/26/2020
# Building for use with laptop 

# Set working directory
setwd("C:\\Users\\aheller\\Desktop\\ESDs\\R\\riogrande-esds\\Working Tables")

library(devtools)
#devtools::install_github("smccord/terradactyl")
# Terradactyl no longer under Sarah's github?
# devtools::install_github("nstauffer/dima.tools")
devtools::install_github("nstauffer/terradactyl")

# Load packages
library(tidyverse)
library(sf)
library(terradactyl)


# Point to the source geodatabase 
source.dsn <- "E:\\Raw Data\\AIMEdtBackup5-28-20.gdb"


# Load study area via shapefile 
study.area.dsn <- "E:\\GIS\\StudyAreaShape.shp"
study.area <- sf::st_read(study.area.dsn)

# Visualize study area
plot(study.area)

# Read in all plots from TerrADat
# Because that data is being pulled from a .gdb with multiple layers, we need to specify the layer we want
tdat.plots <- sf::st_read(dsn = source.dsn, layer = "tblPlots")
save(tdat.plots, file = "tdat.plots.Rdata")

# Check and reproject the study area
tdat.plots <- sf::st_transform(tdat.plots, sf::st_crs(study.area))

# Clip the TerraDat plots to the study area (ignore the warning)
tdat.study.plots <- sf::st_intersection(study.area, tdat.plots)

# Map the clipped plots
plot(tdat.study.plots, max.plot=1)

# Check that the number of plots subsetted matches what you expect
length(unique(tdat.study.plots$PrimaryKey))

# Gather AIM LPI Data
tdat.lpi.tall2019 <- terradactyl::gather.lpi.terradat(source.dsn)
save (tdat.lpi.tall2019, file = "tdat.lpi.tall2019.Rdata")

# Gather plots from LMF
lmf.plots <- sf::st_read(dsn = source.dsn, layer = "POINTCOORDINATES")
save(lmf.plots, file = "lmf.plots.Rdata")

# Check and fix projections, reproject study area
lmf.plots <- sf::st_transform(lmf.plots, sf::st_crs(study.area))

# Clip the LMF plots to the study area (ignore warning)
lmf.study.plots <- sf::st_intersection(study.area, lmf.plots)

# Map study.plots
plot(lmf.study.plots, max.plot=1)

# Check that the number of plots subsetted matches what you expect
length(unique(lmf.study.plots$PrimaryKey))

# Gather LMF LPI Data
lmf.lpi.tall2019 <- terradactyl::gather.lpi(source.dsn, source = "LMF")

#### #### #### #### #### #### #### #### #### ####

# Merge the TerrADat and LMF tall datasets
lpi.tall2019 <- dplyr::full_join(tdat.lpi.tall2019, lmf.lpi.tall2019)

# Get the PrimaryKeys for all LMF plots in the study area, to subset the LPI dataset
lmf.study.PK <- lmf.study.plots["PrimaryKey"] 

# Remove geometry variable from PrimaryKeys
lmf.study.PK$geometry <- NULL
save(lmf.study.PK, file="lmf.study.PK.Rdata")


# Get the PrimaryKeys for TerrADat plots
tdat.study.PK <- tdat.study.plots["PrimaryKey"]

# Remove geometry variable from PrimaryKeys
tdat.study.PK$geometry <- NULL

# Merge LMF and TerrADat PrimaryKeys
study.PK <-rbind(lmf.study.PK, tdat.study.PK)

# Subset lpi.tall to the study area via PrimaryKeys
lpi.tall.study <- merge(lpi.tall2019, study.PK)

species.file.blm <- read.csv("NM_BLM_SpeciesList.csv")

# QC with gather species
# This doesn't work
gather.species <- terradactyl::gather.species(species.file = "C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables\\NM_BLM_SpeciesList.csv",
                                              species.growth.habit.code = "GrowthHabitSub",
                                              growth.habit.file = species.file, growth.habit.code = "GrowthHabitCode")


lpi.pct.cover <- terradactyl::pct.cover.species(lpi.tall = lpi.tall.study, tall = TRUE, by.year = FALSE, by.line = FALSE, hit = "any")

write.csv(lpi.pct.cover, "lpi.foliar.species.csv")



