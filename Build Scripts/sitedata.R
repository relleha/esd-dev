# Building the site data table

# Set working directory
setwd("C:\\Users\\aheller\\Desktop\\ESDs\\R\\riogrande-esds\\Working Tables")

# Assumes study area has been defined (definestudyarea.R)
# Relies on some lists created in definestudyarea.R

# Load packages
library(sf)
library(dplyr)

# Read in the plot information table from TerrADat
tdat.plotinformation.tbl <- sf::st_read(dsn = source.dsn, layer = "tblPlots")

# Subset to study area
tdat.plotinfotbl.study <- merge(tdat.plotinformation.tbl, tdat.study.PK)

# Keep only desired variables
tdat.plotinfotbl.study <- select(tdat.plotinfotbl.study, "PrimaryKey", "PlotID", "EstablishDate", "State", "County", "AvgPrecip", "AvgPrecipUOM",
                                 "Slope", "Aspect", "ESD_SlopeShape", "Elevation", "Longitude", "Latitude")


# Convert to dataframe and remove geometry variable (spatial reference)
tdat.plotinfotbl.study <- as.data.frame(tdat.plotinfotbl.study)
tdat.plotinfotbl.study$geometry <- NULL

# Transform AvgPrecip units of measurement from inches to mm
tdat.plotinfotbl.study$AvgPrecip <- ifelse(tdat.plotinfotbl.study$AvgPrecipUOM %in% c("in"), tdat.plotinfotbl.study$AvgPrecip*25.4, tdat.plotinfotbl.study$AvgPrecip)
tdat.plotinfotbl.study <- select(tdat.plotinfotbl.study, -"AvgPrecipUOM")


# Read in plot information for LMF plots
lmf.plotinformation.tbl <- sf::st_read (dsn = source.dsn, layer = "POINT")

# Subset to study area
lmf.plotinfotbl.study <- merge (lmf.plotinformation.tbl,lmf.study.PK)

# Keep only desired variables
lmf.plotinfotbl.study <- select(lmf.plotinfotbl.study, "PrimaryKey", "STATE", "COUNTY", "MLRA", "VERTICAL_SLOPE_SHAPE",
                                "HORIZONTAL_SLOPE_SHAPE", "SLOPE_PERCENT", "SLOPE_ASPECT")


# Transform states and counties from code to standard abbreviation or name
# Cross reference with a spatial layer in GIS map to determine what codes LMF is using for states and counties
unique(lmf.plotinfotbl.study$STATE, incomparables=FALSE)
lmf.plotinfotbl.study$STATE <- ifelse(lmf.plotinfotbl.study$STATE %in% c(35), "NM", "CO")

# See what counties are present
unique(lmf.plotinfotbl.study$COUNTY, incomparables=FALSE)
lmf.plotinfotbl.study$COUNTY <- ifelse(lmf.plotinfotbl.study$COUNTY %in% c(39), "Rio Arriba",
                                       ifelse(lmf.plotinfotbl.study$COUNTY %in% c(21), "Conejos", "Taos"))

# Transform aspect to numeric value
lmf.plotinfotbl.study <- mutate(lmf.plotinfotbl.study, Aspect = ifelse(SLOPE_ASPECT=="N", 0,
                                                                       ifelse(SLOPE_ASPECT=="NE", 45,
                                                                              ifelse(SLOPE_ASPECT=="E", 90,
                                                                                     ifelse(SLOPE_ASPECT=="SE", 135,
                                                                                            ifelse(SLOPE_ASPECT=="S", 180,
                                                                                                   ifelse(SLOPE_ASPECT=="SW", 225, 270)))))))


# Transform slope shapes to slope shape codes used in TerrADat
lmf.plotinfotbl.study <- mutate(lmf.plotinfotbl.study, Slope_Shape = ifelse(VERTICAL_SLOPE_SHAPE=="concave" & HORIZONTAL_SLOPE_SHAPE=="concave", "CC",
                                                                            ifelse(VERTICAL_SLOPE_SHAPE=="concave" & HORIZONTAL_SLOPE_SHAPE=="linear", "CL",
                                                                                   ifelse(VERTICAL_SLOPE_SHAPE=="concave" & HORIZONTAL_SLOPE_SHAPE=="convex", "CV",
                                                                                          ifelse(VERTICAL_SLOPE_SHAPE=="linear" & HORIZONTAL_SLOPE_SHAPE=="linear", "LL",
                                                                                                 ifelse(VERTICAL_SLOPE_SHAPE=="linear" & HORIZONTAL_SLOPE_SHAPE=="concave", "LC",
                                                                                                        ifelse(VERTICAL_SLOPE_SHAPE=="linear"& HORIZONTAL_SLOPE_SHAPE=="convex", "LV", 
                                                                                                               ifelse(VERTICAL_SLOPE_SHAPE=="convex" & HORIZONTAL_SLOPE_SHAPE=="convex", "VV",
                                                                                                                      ifelse(VERTICAL_SLOPE_SHAPE=="convex" & HORIZONTAL_SLOPE_SHAPE=="linear", "VL", "VC")))))))))
# Generate PlotID for LMF plots (use PrimaryKey)
lmf.plotinfotbl.study$PlotID <- lmf.plotinfotbl.study$PrimaryKey

# Add additional data to LMF.plotinfotbl.study 
# Get latitude & longitude from POINTCOORDINATES
lmf.pointcoordinates <- sf::st_read(dsn = source.dsn, layer = "POINTCOORDINATES")
# Subset to study area
lmf.pointcoordinates <- merge (lmf.pointcoordinates, lmf.study.PK)
# Keep only desired variables
lmf.pointcoordinates <- select(lmf.pointcoordinates, "PrimaryKey", "FIELD_LONGITUDE", "FIELD_LATITUDE")
# Remove geometry and convert to dataframe
lmf.pointcoordinates$geometry <- NULL
lmf.pointcoordinates <- as.data.frame(lmf.pointcoordinates)
# Get elevation and date from GPS table
lmf.gps <- sf::st_read(dsn = source.dsn, layer = "GPS")
# Subset to study area
lmf.gps <- merge(lmf.gps, lmf.study.PK)
# Keep desired variables
lmf.gps <- select(lmf.gps, "PrimaryKey", "ELEVATION", "SURVEY")
# Merge coordinates, date, and elevation with lmf.plotinfotbl.study
lmf.plotinfotbl.study <- merge (lmf.plotinfotbl.study, lmf.pointcoordinates)
lmf.plotinfotbl.study <- merge (lmf.plotinfotbl.study, lmf.gps)

# Convert LMF elevation from feet to meters
lmf.plotinfotbl.study$Elevation <- lmf.plotinfotbl.study$ELEVATION * 0.3048


# Rename variables in lmf.plotinfotbl.study to match tdat.plotinfotbl.study
lmf.plotinfotbl.study <- lmf.plotinfotbl.study %>%
  select(PrimaryKey,
         State = STATE,
         County = COUNTY,
         MLRA,
         Slope = SLOPE_PERCENT,
         Aspect,
         Slope_Shape,
         PlotID,
         Latitude = FIELD_LATITUDE,
         Longitude = FIELD_LONGITUDE,
         Year = SURVEY,
         Elevation)


# Add precip table (csv calculated in arcGIS from PRISM raster)
lmf.precip <- read.csv("lmf_precip.csv")
lmf.plotinfotbl.study <- merge(lmf.plotinfotbl.study, lmf.precip)


# Match fields in tdat.plotinfotbl.study and lmf.plotinfotbl.study so dataframes can be joined
tdat.plotinfotbl.study <- select(tdat.plotinfotbl.study,
                                 PrimaryKey, PlotID, EstablishDate, State, County, AvgPrecip, Slope, Aspect,
                                 Slope_Shape = ESD_SlopeShape, Elevation, Longitude, Latitude)

# Convert EstablishDate to year sampled
tdat.plotinfotbl.study$Year <- format(as.Date(tdat.plotinfotbl.study$EstablishDate, format = "%Y-%m-%d"), "%Y")
tdat.plotinfotbl.study <- select(tdat.plotinfotbl.study, -EstablishDate)



# Add MLRAs to AIM plots
mlras <- read.csv("mlras.csv")
# 48A > 48
mlras <- mlras %>%
  mutate(MLRA = ifelse(MLRARSYM == "48A", "48",
                       ifelse(MLRARSYM == "51", "51",
                              ifelse(MLRARSYM == "36", "36", NA)))) %>%
  select(-MLRARSYM)

tdat.plotinfotbl.study <- left_join(tdat.plotinfotbl.study, mlras, by = "PrimaryKey")
tdat.plotinfotbl.study$MLRA <- ifelse(tdat.plotinfotbl.study$MLRA %in% c(NA), 51, tdat.plotinfotbl.study$MLRA)


# Join lmf and tdat tables vertically 
site.data.table <- rbind(tdat.plotinfotbl.study, lmf.plotinfotbl.study)

# Load in PDIR (csv calculated in ArcMap)
pdir.study <- read.csv("PDIR_73119.csv")
site.data.table <- left_join(site.data.table, pdir.study)

# Load in min temps (calculated in arcmap from USGS Geospatial Gateway raster)
mintemps <- read.csv("mintemps.csv")

site.data.table <- left_join(site.data.table, mintemps)

# Find missing data and add manually as needed
site.data.table[351, "Aspect"] <- 169
site.data.table[356, "Aspect"] <- 118
site.data.table[124, "AvgPrecip"] <- 282
site.data.table[167, "AvgPrecip"] <- 235
site.data.table[406, "Aspect"] <- 194
site.data.table[406, "Slope_Shape"] <- "LL"

# Write to csv
write.csv (site.data.table, "site.data.table.csv")
