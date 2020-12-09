# Terradactyl for AIM and LMF
# 07/01/2019

# This script will load a study area from a shapefile, pull AIM and LMF plots from the TerrADat
# database and subset them to the defined study area, and pull species foliar cover data 
# from the line point intercept method to produce a tall table of foliar cover by species.
# Plots are referenced by their PrimaryKey, a code unique to each plot. 

# Set working directory
setwd("C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables")

# Install/load
library(devtools)
library(tidyverse)
library(sf)
library(plyr)

###### DEFINE STUDY AREA
# Point to the source geodatabase 
source.dsn <-"D:\\GIS\\TerrADat_070119.gdb"

# Load study area via shapefile 
study.area.dsn <- "D:\\GIS\\StudyAreaShape.shp"
study.area <- sf::st_read(study.area.dsn)

# Visualize study area
plot(study.area)

# Read in AIM plots from TerrADat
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

# Repeat for LMF plots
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

# Get the PrimaryKeys for all LMF plots in the study area
lmf.study.PK <- lmf.study.plots["PrimaryKey"] 
# Remove geometry variable from PrimaryKeys
lmf.study.PK$geometry <- NULL
# Get the PrimaryKeys for AIM plots
tdat.study.PK <- tdat.study.plots["PrimaryKey"]
# Remove geometry variable from PrimaryKeys
tdat.study.PK$geometry <- NULL
# Merge LMF and TerrADat PrimaryKeys
study.PK <-rbind(lmf.study.PK, tdat.study.PK)


###### READ IN SITE DATA
# Read in AIM site data
tdat.plotinformation.tbl <- sf::st_read(dsn = source.dsn, layer = "tblPlots")
# Subset to study area
tdat.plotinfotbl.study <- subset(tdat.plotinformation.tbl,
                                 tdat.plotinformation.tbl$PrimaryKey %in% tdat.study.PK$PrimaryKey)
# Read in LMF site data
lmf.plotinformation.tbl <- sf::st_read (dsn = source.dsn, layer = "POINT")
# Subset to study area
lmf.plotinfotbl.study <- subset(lmf.plotinformation.tbl, 
                                lmf.plotinformation.tbl$PrimaryKey %in% lmf.study.PK$PrimaryKey)

# Customize AIM site data
# Keep only desired variables
names(tdat.plotinfotbl.study)
tdat.plotinfotbl.study <- select(tdat.plotinfotbl.study,
                                 PrimaryKey, PlotID, EstablishDate, State, County, AvgPrecip, AvgPrecipUOM,
                                 Slope, Aspect,
                                 Slope_Shape = ESD_SlopeShape, Elevation, Longitude, Latitude)
# Convert to dataframe and remove geometry variable (spatial reference)
tdat.plotinfotbl.study <- as.data.frame(tdat.plotinfotbl.study)
tdat.plotinfotbl.study$geometry <- NULL
tdat.plotinfotbl.study <- select(tdat.plotinfotbl.study, -SHAPE)
# Transform AvgPrecip units of measurement to mm when recorded in inches 
tdat.plotinfotbl.study$AvgPrecip <- ifelse(tdat.plotinfotbl.study$AvgPrecipUOM %in% c("in"), tdat.plotinfotbl.study$AvgPrecip*25.4, tdat.plotinfotbl.study$AvgPrecip)
tdat.plotinfotbl.study <- select(tdat.plotinfotbl.study, -"AvgPrecipUOM")

# Customize LMF site data
# Keep only desired variables
names(lmf.plotinfotbl.study)
lmf.plotinfotbl.study <- select(lmf.plotinfotbl.study, "PrimaryKey", "STATE", "COUNTY", "MLRA", "VERTICAL_SLOPE_SHAPE",
                                "HORIZONTAL_SLOPE_SHAPE", "SLOPE_PERCENT", "SLOPE_ASPECT")
# Transform states and counties from code to standard abbreviation or name
# Cross reference with a spatial layer in GIS map to determine what codes LMF is using for states and counties
# Change state codes
unique(lmf.plotinfotbl.study$STATE, incomparables=FALSE)
lmf.plotinfotbl.study$STATE <- ifelse(lmf.plotinfotbl.study$STATE == 35, "NM", "CO")
# Change county codes
unique(lmf.plotinfotbl.study$COUNTY, incomparables=FALSE)
lmf.plotinfotbl.study$COUNTY <- ifelse(lmf.plotinfotbl.study$COUNTY == 39, "Rio Arriba",
                                       ifelse(lmf.plotinfotbl.study$COUNTY == 21, "Conejos", "Taos"))
# Transform aspect to numeric value
lmf.plotinfotbl.study <- mutate(lmf.plotinfotbl.study, Aspect = ifelse(SLOPE_ASPECT=="N", 0,
                                                                       ifelse(SLOPE_ASPECT=="NE", 45,
                                                                              ifelse(SLOPE_ASPECT=="E", 90,
                                                                                     ifelse(SLOPE_ASPECT=="SE", 135,
                                                                                            ifelse(SLOPE_ASPECT=="S", 180,
                                                                                                   ifelse(SLOPE_ASPECT=="SW", 225, 270)))))))
# Transform slope shapes to slope shape codes used by AIM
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
# Add additional data to LMF.plotinfotbl.study to create a dataframe compatible with the one housing AIM site data
# Get latitude & longitude from POINTCOORDINATES
lmf.pointcoordinates <- sf::st_read(dsn = source.dsn, layer = "POINTCOORDINATES")
# Subset to study area
lmf.pointcoordinates <- subset(lmf.pointcoordinates, 
                               lmf.pointcoordinates$PrimaryKey %in% lmf.study.PK$PrimaryKey)
# Keep only desired variables
lmf.pointcoordinates <- select(lmf.pointcoordinates, "PrimaryKey", "FIELD_LONGITUDE", "FIELD_LATITUDE")
# Remove geometry and convert to dataframe
lmf.pointcoordinates$geometry <- NULL
lmf.pointcoordinates <- as.data.frame(lmf.pointcoordinates)
# Get elevation and date from LMF GPS table
lmf.gps <- sf::st_read(dsn = source.dsn, layer = "GPS")
# Subset to study area
lmf.gps <- subset(lmf.gps, lmf.gps$PrimaryKey %in% lmf.study.PK$PrimaryKey)
# Keep desired variables
lmf.gps <- select(lmf.gps, "PrimaryKey", "ELEVATION", "SURVEY")
# Merge coordinates, date, and elevation with lmf.plotinfotbl.study
lmf.plotinfotbl.study <- merge(lmf.plotinfotbl.study, lmf.pointcoordinates) 
lmf.plotinfotbl.study <- merge(lmf.plotinfotbl.study, lmf.gps)
# Convert LMF elevation from feet to meters
lmf.plotinfotbl.study$Elevation <- lmf.plotinfotbl.study$ELEVATION * 0.3048
# Rename variables in lmf.plotinfotbl.study to match tdat.plotinfotbl.study so tables can be joined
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
# Add precipitation data (csv calculated in arcGIS from PRISM raster)
lmf.precip <- read.csv("lmf_precip.csv")
lmf.plotinfotbl.study <- merge(lmf.plotinfotbl.study, lmf.precip)


# Extract year sampled from EstablishDate variable
tdat.plotinfotbl.study$Year <- format(as.Date(tdat.plotinfotbl.study$EstablishDate, format = "%Y-%m-%d"), "%Y")
tdat.plotinfotbl.study <- select(tdat.plotinfotbl.study, -EstablishDate)
# Add MLRAs to AIM plots (file created via join in ArcMap)
mlras <- read.csv("mlras.csv")
# Change 48A to 48
mlras <- mlras %>%
  mutate(MLRA = ifelse(MLRARSYM == "48A", "48",
                       ifelse(MLRARSYM == "51", "51",
                              ifelse(MLRARSYM == "36", "36", NA)))) %>%
  select(-MLRARSYM)
# Join with plot data
tdat.plotinfotbl.study <- left_join(tdat.plotinfotbl.study, mlras, by = "PrimaryKey")

# Join LMF and AIM tables vertically 
names(tdat.plotinfotbl.study)
names(lmf.plotinfotbl.study)
site.data.table <- rbind(tdat.plotinfotbl.study, lmf.plotinfotbl.study)

# Join any other variables that were derived external to TerrADat (e.g. in ArcMap)
# To simplify, combine into a single csv file so one join adds all variables
# Load in PDIR (csv calculated in ArcMap)
pdir.study <- read.csv("PDIR_73119.csv")
site.data.table <- left_join(site.data.table, pdir.study)
# Load in min temps (calculated in arcmap from USGS Geospatial Gateway raster)
mintemps <- read.csv("mintemps.csv")
site.data.table <- left_join(site.data.table, mintemps)

# Find missing data and revise as needed
missingdatacheck <- site.data.table[rowSums(is.na(site.data.table)) > 0, ]
# site.data.table[364, "Aspect"] <- 194
# site.data.table[364, "Slope_Shape"] <- "LL"
# site.data.table[40, "AvgPrecip"] <- 234
# site.data.table[54, "AvgPrecip"] <- 244
# site.data.table[66, "AvgPrecip"] <- 281

# Write to csv
write.csv (site.data.table, "site.data.table.csv")



###### GATHER SOIL DATA
#  Read in tblSoilPitHorizons from TerrADat
tdat.soilpithorizons <- sf::st_read(dsn = source.dsn, layer = "tblSoilPitHorizons")
# Subset to study area
tdat.soils.study <- subset(tdat.soilpithorizons, tdat.soilpithorizons$PrimaryKey %in% tdat.study.PK$PrimaryKey) 
# Check that the number of plots matches what is expected
length(unique(tdat.soils.study$PrimaryKey))
# Clean data table to remove unneccessary variables
tdat.soils.study <- select(tdat.soils.study, PrimaryKey, HorizonDepthUpper, Texture, PercentClay = ESD_PctClay, TotalFragments = RockFragments, 
                           Effer, HorizonDepthLower, Modifier = ESD_HorizonModifier, GR_Vol = ESD_FragVolPct, CB_Vol = ESD_FragVolPct2, 
                           ST_Vol = ESD_FragVolPct3, ESD_Hue, ESD_Value, ESD_Chroma, ESD_Color)
# Add horizon numbers
# First convert horizon depths from numeric to factor
tdat.soils.study$HorizonDepthUpper <- as.numeric(as.character(tdat.soils.study$HorizonDepthUpper))
tdat.soils.study$HorizonDepthLower <- as.numeric(as.character(tdat.soils.study$HorizonDepthLower))
# Sort horizons from top to bottom
tdat.soils.study <- plyr::ddply(tdat.soils.study, 'PrimaryKey', function(x) {x[order(x$HorizonDepthUpper),]})
# Add a column of horizon numbers as proxies for horizon designations 
tdat.soils.study <- plyr::ddply(tdat.soils.study, .(PrimaryKey), mutate, HorizonNumber = seq_along(HorizonDepthUpper))
# Look for any PercentClay values that don't fall within the bounds of the assigned texture class
tdat.soils.study <- mutate(tdat.soils.study, ClayQC = ifelse(Texture=="COS" | Texture=="FS" | Texture=="S" | Texture=="VFS" & PercentClay < 11, "Yes",
                                                             ifelse(Texture=="LCOS" | Texture=="LFS" | Texture=="LS" | Texture=="LVFS" & PercentClay > 9 & PercentClay < 16, "Yes",
                                                                    ifelse(Texture=="COSL" | Texture=="FSL" | Texture=="SL" | Texture=="VFSL" & PercentClay > 14 & PercentClay < 21, "Yes",
                                                                           ifelse(Texture=="SCL" & PercentClay > 19 & PercentClay < 36, "Yes",
                                                                                  ifelse(Texture=="SC" & PercentClay > 34 & PercentClay < 56, "Yes",  
                                                                                         ifelse(Texture=="L" & PercentClay > 6 & PercentClay < 29, "Yes",
                                                                                                ifelse(Texture=="CL" | Texture=="SICL" & PercentClay > 26 & PercentClay < 41, "Yes",
                                                                                                       ifelse(Texture=="SIL" & PercentClay < 29, "Yes",
                                                                                                              ifelse(Texture=="C" & PercentClay > 39 & PercentClay < 100, "Yes", 
                                                                                                                     ifelse(Texture=="SI" & PercentClay < 13, "Yes",
                                                                                                                            ifelse(Texture=="SIC" & PercentClay > 39 & PercentClay < 61, "Yes", "No"))))))))))))
# Replace incorrect PercentClay with NA
# These horizons will have a ClayEst (estimate) instead of PercentClay, calculated from the midpoint of the assigned texture class
tdat.soils.study$PercentClay <- ifelse(tdat.soils.study$ClayQC %in% c('No', NA), NA, tdat.soils.study$PercentClay)
# Remove QC column from tdat.soils.study
tdat.soils.study <- select(tdat.soils.study, -ClayQC)
# QC for texture modifiers
tdat.soils.study$GR_Vol <- as.numeric(as.character(tdat.soils.study$GR_Vol))
tdat.soils.study$CB_Vol <- as.numeric(as.character(tdat.soils.study$CB_Vol))
tdat.soils.study$ST_Vol <- as.numeric(as.character(tdat.soils.study$ST_Vol))
tdat.soils.study$GR_Vol[is.na(tdat.soils.study$GR_Vol)] <- 0
tdat.soils.study$CB_Vol[is.na(tdat.soils.study$CB_Vol)] <- 0
tdat.soils.study$ST_Vol[is.na(tdat.soils.study$ST_Vol)] <- 0
# Add texture modifiers for plots where they are missing but indicated by the volume of fragments recorded
tdat.soils.study <- mutate(tdat.soils.study, TextureModifier = ifelse(GR_Vol > CB_Vol & GR_Vol > ST_Vol & GR_Vol > 14 & GR_Vol < 35, "GR",
                                                                      ifelse(GR_Vol > CB_Vol & GR_Vol > ST_Vol & GR_Vol > 34 & GR_Vol < 61, "VGR",
                                                                             ifelse(GR_Vol > CB_Vol & GR_Vol > ST_Vol & GR_Vol > 60 & GR_Vol < 91, "XGR",
                                                                                    ifelse(CB_Vol > GR_Vol | CB_Vol == GR_Vol & CB_Vol > ST_Vol & CB_Vol > 14 & CB_Vol < 35, "CB",
                                                                                           ifelse(CB_Vol > GR_Vol | CB_Vol == GR_Vol & CB_Vol > ST_Vol & CB_Vol > 34 & CB_Vol < 61, "VCB",
                                                                                                  ifelse(CB_Vol > GR_Vol | CB_Vol == GR_Vol & CB_Vol > ST_Vol & CB_Vol > 60 & CB_Vol < 91, "XCB",
                                                                                                         ifelse(ST_Vol > GR_Vol | ST_Vol == GR_Vol & ST_Vol > CB_Vol | ST_Vol == CB_Vol & ST_Vol > 14 & ST_Vol < 35, "ST",
                                                                                                                ifelse(ST_Vol > GR_Vol | ST_Vol == GR_Vol & ST_Vol > CB_Vol | ST_Vol == CB_Vol & ST_Vol > 34 & ST_Vol < 61, "VST",
                                                                                                                       ifelse(ST_Vol > GR_Vol | ST_Vol == GR_Vol & ST_Vol > CB_Vol | ST_Vol == CB_Vol & ST_Vol > 60 & ST_Vol < 91, "XST", NA))))))))))
# Add custom texture modifier for soil horizons where fragment classes weren't recorded but total fragments were recorded
tdat.soils.study <- mutate(tdat.soils.study, TextureModifier = ifelse(is.na(TextureModifier) & TotalFragments > 14 & TotalFragments < 35, "Fr", 
                                                                      ifelse(is.na(TextureModifier) & TotalFragments > 34 & TotalFragments < 61, "VFr",
                                                                             ifelse(is.na(TextureModifier) & TotalFragments > 60 & TotalFragments < 91, "XFr", TextureModifier))))





# Read in LMF soils data from SOILHORIZON table
lmfsoilpithorizons <- sf::st_read(dsn = source.dsn, layer="SOILHORIZON")
# Subset to study area
lmf.soils.study <- subset(lmfsoilpithorizons, lmfsoilpithorizons$PrimaryKey %in% lmf.study.PK$PrimaryKey)
# Check that the number of plots matches what is expected
length(unique(lmf.soils.study$PrimaryKey))
# Clean data to remove unnecessary variables and rename variables as needed to be compatible with AIM plots
lmf.soils.study <- select(lmf.soils.study, PrimaryKey, HorizonNumber = SEQNUM, HorizonDepthLower = DEPTH, Texture = HORIZON_TEXTURE,
                          TextureModifier = TEXTURE_MODIFIER, Effer = EFFERVESCENCE_CLASS)
# Convert texture and texture modifier codes to uppercase and match codes to AIM codes
lmf.soils.study <- mutate_at(lmf.soils.study, .vars="Texture", .funs=(toupper))
lmf.soils.study <- mutate_at(lmf.soils.study, .vars="TextureModifier", .funs=(toupper))
lmf.soils.study <- mutate(lmf.soils.study, TextureModifier = ifelse(TextureModifier == "GR" | TextureModifier == "GRF" | TextureModifier == "GRM" | TextureModifier == "GRC", "GR",
                                                                    ifelse(TextureModifier == "GRV", "VGR",
                                                                           ifelse(TextureModifier == "GRX", "XGR",
                                                                                  ifelse(TextureModifier == "CB", "CB",
                                                                                         ifelse(TextureModifier == "CVB", "VCB",
                                                                                                ifelse(TextureModifier == "CBX", "XCB",
                                                                                                       ifelse(TextureModifier == "ST", "ST",
                                                                                                              ifelse(TextureModifier == "STV", "VST",
                                                                                                                     ifelse(TextureModifier == "STX", "XST",
                                                                                                                            ifelse(TextureModifier == "BY", "BY",
                                                                                                                                   ifelse(TextureModifier == "BYX", "XBY", NA)))))))))))) 
# Convert horizon depth units of measurement from inches to cm (LMF) 
lmf.soils.study$HorizonDepthLower <- lmf.soils.study$HorizonDepthLower * 2.54
# Sort horizons from top to bottom
lmf.soils.study <- ddply(lmf.soils.study, 'PrimaryKey', function(x) {x[order(x$HorizonNumber),]})
# Add a column to approximate horizon depth upper (missing from LMF soils)
lmf.soils.study <- lmf.soils.study %>%
  mutate(HorizonDepthUpper = ifelse(HorizonNumber == 1, 0, NA))
# Manually edit for horizons lower than 0
# This should be automated but how? Need to figure out how to use value from the preceding horizon to create the beginning of the next
lmf.soils.study[2, "HorizonDepthUpper"] <- 15
lmf.soils.study[5, "HorizonDepthUpper"] <- 8
lmf.soils.study[6, "HorizonDepthUpper"] <- 36
lmf.soils.study[8, "HorizonDepthUpper"] <- 5
lmf.soils.study[9, "HorizonDepthUpper"] <- 20
lmf.soils.study[11, "HorizonDepthUpper"] <- 10
lmf.soils.study[13, "HorizonDepthUpper"] <- 8
lmf.soils.study[14, "HorizonDepthUpper"] <- 36
lmf.soils.study[16, "HorizonDepthUpper"] <- 10
lmf.soils.study[18, "HorizonDepthUpper"] <- 13
lmf.soils.study[20, "HorizonDepthUpper"] <- 5
lmf.soils.study[21, "HorizonDepthUpper"] <- 25
lmf.soils.study[23, "HorizonDepthUpper"] <- 5
# Add an estimate for total fragments using the midpoint of the texture modifier class
# LMF uses the NASIS codes from the Fieldbook for Describing and Sampling Soils
lmf.soils.study <- mutate(lmf.soils.study, TotalFragmentsEst=ifelse(TextureModifier == "XST" | TextureModifier=="XCB" | TextureModifier=="XGR", 75,
                                                                    ifelse(TextureModifier == "VST" | TextureModifier=="VCB" | TextureModifier=="VGR", 47.5,
                                                                           ifelse(TextureModifier == "ST" | TextureModifier=="CB" | TextureModifier=="GR", 25,
                                                                                  ifelse(TextureModifier=="NONE", 0, NA)))))
# Add fields to the LMF soils table for missing variables to match tdat.soils.study, in order to use rbind function 
lmf.soils.study$PercentClay <- NA
lmf.soils.study$TotalFragments <- NA
lmf.soils.study$GR_Vol <- NA
lmf.soils.study$CB_Vol <- NA
lmf.soils.study$ST_Vol <- NA
lmf.soils.study$ESD_Hue <- NA
lmf.soils.study$ESD_Value <- NA
lmf.soils.study$ESD_Chroma <- NA
lmf.soils.study$ESD_Color <- NA
# Add fields to the AIM soils table to match lmf.soils.study, in order to use rbind function
tdat.soils.study$TotalFragmentsEst <- NA
tdat.soils.study <- select(tdat.soils.study, -Modifier)
# Do variables match?
names(tdat.soils.study)
names(lmf.soils.study)
# Merge tables vertically
soil.data.table <- rbind(tdat.soils.study, lmf.soils.study)


# Add percent clay estimate using midpoint value of texture class
# Values are derived from the texture.class.awc dataframe generated by running Jeb's code
# to calculate available water holding capacity (AWC)
soil.data.table <- mutate(soil.data.table, ClayEst = ifelse(Texture=="COS" | Texture=="FS" | Texture=="S" | Texture=="VFS", 4,
                                                            ifelse(Texture=="LCOS" | Texture=="LFS" | Texture=="LS" | Texture=="LVFS" | Texture=="SI", 6,
                                                                   ifelse(Texture=="COSL" | Texture=="FSL" | Texture=="SL" | Texture=="VFSL", 10,
                                                                          ifelse(Texture=="SIL", 14,
                                                                                 ifelse(Texture=="L", 19,
                                                                                        ifelse(Texture=="SCL", 27,
                                                                                               ifelse(Texture=="CL" | Texture=="SICL", 34,
                                                                                                      ifelse(Texture=="SC", 42,
                                                                                                             ifelse(Texture=="SIC", 47,
                                                                                                                    ifelse(Texture=="C", 63, NA)))))))))))
# Add percent sand estimate using midpoint value of texture class
# Values are derived from the texture.class.awc dataframe generated by running Jeb's code
# to calculate available water holding capacity (AWC)
soil.data.table <- mutate(soil.data.table, SandEst = ifelse(Texture=="SI" | Texture=="SIC", 7,
                                                            ifelse(Texture=="SICL", 10,
                                                                   ifelse(Texture=="C", 20,
                                                                          ifelse(Texture=="SIL", 21,
                                                                                 ifelse(Texture=="CL", 32,
                                                                                        ifelse(Texture=="L", 41,
                                                                                               ifelse(Texture=="SC", 51,
                                                                                                      ifelse(Texture=="SCL", 59,
                                                                                                             ifelse(Texture=="COSL" | Texture=="FSL" | Texture=="SL" | Texture=="VFSL", 65,
                                                                                                                    ifelse(Texture=="LCOS" | Texture=="LFS" | Texture=="LS" | Texture=="LVFS", 82,
                                                                                                                           ifelse(Texture=="COS" | Texture=="FS" | Texture=="S" | Texture=="VFS", 91, NA))))))))))))
# Collapse variables
# Bring values from TotalFragmentsEst into TotalFragments, when TotalFragments is missing
soil.data.table$TotalFragments[is.na(soil.data.table$TotalFragments)] <- soil.data.table$TotalFragmentsEst[is.na(soil.data.table$TotalFragments)]
# Bring ClayEst into PercentClay, when PercentClay is missing
soil.data.table$PercentClay[is.na(soil.data.table$PercentClay)] <- soil.data.table$ClayEst[is.na(soil.data.table$PercentClay)]
# Check that the number of plots in the final soils table matches what is expected
length(unique(soil.data.table$PrimaryKey))
# Write to table
write.csv (soil.data.table, "soil.data.table.csv")



###### GATHER LPI DATA
# Gather AIM LPI Data
tdat.lpi.tall <- gather_lpi (source.dsn, file_type="gdb", source = "TerrADat")
# Gather LMF LPI Data
lmf.lpi.tall <- gather_lpi(source.dsn, file_type="gdb", source = "LMF")
# Merge the TerrADat and LMF tall datasets
lpi.tall <- dplyr::full_join(tdat.lpi.tall, lmf.lpi.tall)
# Subset lpi.tall to the study area via PrimaryKeys
lpi.tall.study <- subset(lpi.tall, lpi.tall$PrimaryKey %in% study.PK$PrimaryKey)
# Read in species file from csv document
# In NM, this document is used to populate DIMA databases for AIM data collection and 
# provides the proper plant codes based on the USDA PLANTS database, as well as classification
# of noxious plant species as defined by state BLM botanists
species_file <- "C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables\\NM_BLM_SpeciesList.csv"
# Gather species
gather.species <- gather_species(species_file, species_growth_habit_code = "GrowthHabitSub",
                                              growth_habit_file = species_file, growth_habit_code = "GrowthHabitCode")
# Create a tall LPI table
lpi.pct.cover <- pct_cover(lpi_tall = lpi.tall.study, tall = TRUE, by_line = FALSE, hit = "any", code)


###### GROUP LPI DATA BY FUNCTIONAL GROUPS
# Filter out LPI hits to exclude indicators other than species
lpi.foliar.species <- lpi.pct.cover
lpi.foliar.species <- subset(lpi.foliar.species, nchar(as.character(lpi.foliar.species$indicator)) >3)
unique(lpi.foliar.species$indicator)
lpi.foliar.species <- select(lpi.foliar.species, PrimaryKey, Species = indicator, percent)
# Read in functional group csv
# This was developed manually by opening the lpi.foliar.species.csv and assigning each species to its desired funcitonal group
fgroup.codes.genera <- read.csv("fgroup.codes.genera.csv")
# Merge functional group codes with foliar data
fgroups.foliar.genera <- merge(lpi.foliar.species, fgroup.codes.genera, by = "Species", all = TRUE)
# Reduces species/groups from 259 to 102
# Keep only rows where percent > 0
fgroups.foliar.genera <- filter(fgroups.foliar.genera, percent > 0)




fgroups.foliar.genera <- dplyr::select(fgroups.foliar.genera, PrimaryKey, Presence = percent, Group)
sprich.foliar.comb <- rbind(fgroups.foliar.genera, sprich)
sprich.foliar.comb <- sprich.foliar.comb %>%
  group_by(PrimaryKey, Group) %>%
  summarize(Percent = sum(Presence))
sprich.foliar.comb <- na.omit(sprich.foliar.comb)
# Spread to wide table
sprich.foliar.comb <- sprich.foliar.comb %>%
  spread(Group, Percent)
str(sprich.foliar.comb)
# Replace NA with 0
sprich.foliar.comb <- mutate_if(sprich.foliar.comb, is.numeric, ~replace(., is.na(.), 0))






# Load full species list 
species.study <- lpi.foliar.species$Species
species.study <- unique(species.study)
# 294 unique species
species.study <- data.frame ("SpeciesCode" = species.study)
species.study <- arrange(species.study, SpeciesCode)

# Write species.study to csv and manually add functional group codes
write.csv(species.study, "species.study.csv")

# Import edited list
fgroup.codes <- read.csv("fgroup.codes.csv")
names(fgroup.codes)[names(fgroup.codes)=="SpeciesCode"] <- "Species"

# Join edited codes with lpi.foliar.species
fgroups.foliar <- merge(lpi.foliar.species, fgroup.codes, by = "Species", all = TRUE)

# Convert from long to wide, drop 0s, summarize
fgroups.foliar  <- fgroups.foliar %>%
  filter(percent > 0) %>%
  spread(Group, percent) %>%
  group_by(PrimaryKey) %>%
  summarise_at(vars(ABCO:Yucca), sum, na.rm = TRUE)


write.csv(fgroups.foliar, "fgroups.foliar.csv")





