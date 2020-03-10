# Calculate TWI

# Install packages
library(raster)
library(rgdal)
library(sp)
library(dynatopmodel)

# Load raster
dem <- raster("C:\\Users\\aheller\\Desktop\\ESDs\\GIS\\studyDEMproj.tif")
dem

twi <- upslope.area(DEM, atb = TRUE)


# Reproject raster
dem.p <- projectRaster(DEMproj, crs = crs(dem))

