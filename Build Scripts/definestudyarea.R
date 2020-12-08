# Terradactyl for AIM and LMF
# 07/01/2019

# Set working directory
setwd("C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables")

# Install/load
library(devtools)
devtools::install_github("nstauffer/terradactyl")
library(tidyverse)
library(sf)
library(terradactyl)


# Point to the source geodatabase 
source.dsn <-"C://Users//aheller//Desktop//ESDs//GIS/TerrADat_070119.gdb"

# Load study area via shapefile 
study.area.dsn <- "C://Users//aheller//Desktop/ESDs//R//StudyAreaShape.shp"
study.area <- sf::st_read(study.area.dsn)

# Visualize study area
plot(study.area)

# Read in all plots from TerrADat
# Because that data is being pulled from a .gdb with multiple layers, the desired layer must be specified
tdat.plots <- sf::st_read(dsn = source.dsn, layer = "tblPlots")
save(tdat.plots, file = "tdat.plots.Rdata")

# Check and reproject the study area
tdat.plots <- sf::st_transform(tdat.plots, sf::st_crs(study.area))

# Clip the TerraDat plots to the study area (ignore the warning)
tdat.study.plots <- sf::st_intersection(study.area, tdat.plots)

# Map the clipped plots
plot(tdat.study.plots, max.plot=1)

# Check that the number of plots in subset matches what is expected
length(unique(tdat.study.plots$PrimaryKey))

# Gather AIM LPI Data
tdat.lpi.tall <- terradactyl::gather_lpi (source.dsn, file_type="gdb", source = "TerrADat")
save (tdat.lpi.tall, file = "tdat.lpi.tall.Rdata")

# Gather plots from LMF
lmf.plots <- sf::st_read(dsn = source.dsn, layer = "POINTCOORDINATES")
save(lmf.plots, file = "lmf.plots.Rdata")

# Check and fix projections, reproject study area
lmf.plots <- sf::st_transform(lmf.plots, sf::st_crs(study.area))

# Clip the LMF plots to the study area (ignore warning)
lmf.study.plots <- sf::st_intersection(study.area, lmf.plots)

# Map study.plots
plot(lmf.study.plots, max.plot=1)

# Check that the number of plots subsetted matches what is expected
length(unique(lmf.study.plots$PrimaryKey))

# Gather LMF LPI Data
lmf.lpi.tall <- terradactyl::gather_lpi(source.dsn, file_type="gdb", source = "LMF")

###################################################################

# Merge the TerrADat and LMF tall datasets
lpi.tall <- dplyr::full_join(tdat.lpi.tall, lmf.lpi.tall)

# Get the PrimaryKeys for all LMF plots in the study area, in order to subset the LPI dataset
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
lpi.tall.study <- merge(lpi.tall, study.PK)

# Read in species file from csv document
species_file <- "C:\\Users\\aheller\\Desktop\\ESDs\\R\\riogrande-esds\\Working Tables\\NM_BLM_SpeciesList.csv"

# QC with gather species
gather.species <- terradactyl::gather_species(species_file, species_growth_habit_code = "GrowthHabitSub",
                                              growth_habit_file = species_file, growth_habit_code = "GrowthHabitCode")


lpi.pct.cover <- terradactyl::pct_cover_species(lpi_tall = lpi.tall.study, tall = TRUE, by_year = FALSE, by_line = FALSE, hit = "any")

write.csv(lpi.pct.cover, "lpi.foliar.species.csv")



