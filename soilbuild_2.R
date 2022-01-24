# This script will pull soil data for AIM and LMF plots from the TerrADat database 
# and also develop derivatives and covariates from the original soil data that are useful for
# ecosystem classification
# This script should be run after definestudyarea.R and relies on definitions established within that script

# Set working directory
setwd("C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables")

# Install/load
library(devtools)
library(tidyverse)
library(sf)
library(plyr)

###### GATHER SOIL DATA
#  Read in tblSoilPitHorizons from TerrADat
tdat.soilpithorizons <- sf::st_read(dsn = source.dsn, layer = "tblSoilPitHorizons")
# Subset to study area
tdat.soils.study <- subset(tdat.soilpithorizons, tdat.soilpithorizons$PrimaryKey %in% tdat.study.PK$PrimaryKey) 
# Check that the number of plots matches what is expected
length(unique(tdat.soils.study$PrimaryKey))
# Clean data table to remove unneccessary variables
tdat.soils.study <- select(tdat.soils.study, PrimaryKey, HorizonDepthUpper, Texture, PercentClay = ESD_PctClay, TotalFragments = RockFragments, 
                           Effer, HorizonDepthLower, GR_Vol = ESD_FragVolPct, CB_Vol = ESD_FragVolPct2, 
                           ST_Vol = ESD_FragVolPct3)
# Add horizon numbers
horizons <- tdat.soils.study %>%
  select(PrimaryKey, HorizonDepthUpper) %>%
  arrange(PrimaryKey, HorizonDepthUpper)
# Add a column of horizon numbers as proxies for horizon designations 
horizons <- plyr::ddply(horizons, .(PrimaryKey), mutate, HorizonNumber = seq_along(HorizonDepthUpper))
# Join with main table
tdat.soils.study <- left_join(tdat.soils.study, horizons)
# Remote plyr package as it masks other functions and it is not used again
detach("package:plyr", unload=TRUE)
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
# Convert fragment classes to numeric (they import as character)
str(tdat.soils.study)
tdat.soils.study$GR_Vol <- as.numeric(tdat.soils.study$GR_Vol)
tdat.soils.study$CB_Vol <- as.numeric(tdat.soils.study$CB_Vol)
tdat.soils.study$ST_Vol <- as.numeric(tdat.soils.study$ST_Vol)
# Convert NA to 0
tdat.soils.study$GR_Vol[is.na(tdat.soils.study$GR_Vol)] <- 0
tdat.soils.study$CB_Vol[is.na(tdat.soils.study$CB_Vol)] <- 0
tdat.soils.study$ST_Vol[is.na(tdat.soils.study$ST_Vol)] <- 0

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
lmf.soils.study <- mutate(lmf.soils.study, HorizonDepthUpper = ifelse(is.na(HorizonDepthUpper), HorizonDepthLower, HorizonDepthUpper))
# Add fields to the LMF soils table for missing variables to match tdat.soils.study, in order to use rbind function 
lmf.soils.study$PercentClay <- NA
lmf.soils.study$TotalFragments <- NA
lmf.soils.study$GR_Vol <- NA
lmf.soils.study$CB_Vol <- NA
lmf.soils.study$ST_Vol <- NA
# Estimate total fragments based on texture modifier
lmf.soils.study <- mutate(lmf.soils.study, TotalFragmentsEst=ifelse(TextureModifier == "XST" | TextureModifier=="XCB" | TextureModifier=="XGR", 75,
                                                                    ifelse(TextureModifier == "VST" | TextureModifier=="VCB" | TextureModifier=="VGR", 47.5,
                                                                           ifelse(TextureModifier == "ST" | TextureModifier=="CB" | TextureModifier=="GR", 25,
                                                                                  ifelse(TextureModifier=="NONE", 0, NA)))))


lmf.soils.study <- select(lmf.soils.study, -TextureModifier)
tdat.soils.study$TotalFragmentsEst <- NA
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
# Change PrimaryKey to factor
soil.data.table$PrimaryKey <- as.factor(soil.data.table$PrimaryKey)
# Save output
write.csv(soil.data.table, "soil.data.table.csv")





###### ADD ADDITIONAL SOIL COVARIATES AND DERIVATIVES
# First, convert effervescence classes to ordinal values
soil.standards <- mutate(soil.data.table, OrdinalEffervescence = ifelse(Effer == "NE", 1,
                                                                        ifelse(Effer == "VS", 2,
                                                                               ifelse(Effer == "SL", 3,
                                                                                      ifelse(Effer == "ST", 4, 
                                                                                             ifelse(Effer == "VE", 5, NA))))))
# Create numeric texture classes
Texture <- unique(soil.standards$Texture)
# Create numeric vector (check to see how many soil textures there are)
view(Texture)
n <- c(1:13, "NA")
texturekey <- data.frame(Texture, n)
soil.standards <- left_join(soil.standards, texturekey)
# Create an integer vector for use in ifelse
soil.standards$HorizonDepthLower <- as.integer(soil.standards$HorizonDepthLower)
soil.standards$HorizonDepthUpper <- as.integer(soil.standards$HorizonDepthUpper)
# Extract clay at standard depths
soil.standards <- soil.standards %>%
  mutate(Clay0 = ifelse(HorizonDepthUpper == 0 | HorizonDepthUpper == 1, PercentClay, NA_integer_),
         Clay15 = ifelse(HorizonDepthUpper < 15 & 14 < HorizonDepthLower, PercentClay, NA_integer_),
         Clay30 = ifelse(HorizonDepthUpper < 30 & 29 < HorizonDepthLower, PercentClay, NA_integer_),
         Clay60 = ifelse(HorizonDepthUpper < 60 & 59 < HorizonDepthLower, PercentClay, NA_integer_))
# Extract texture at standard depths
soil.standards <- dplyr::rename(soil.standards, TextureCode = n)
soil.standards$TextureCode <- as.integer(soil.standards$TextureCode)
soil.standards <- soil.standards %>%
  mutate(Texture0 = if_else(HorizonDepthUpper == 0 | HorizonDepthUpper == 1, TextureCode, NA_integer_),
         Texture15 = if_else(HorizonDepthUpper < 15 & 14 < HorizonDepthLower, TextureCode, NA_integer_),
         Texture30 = if_else(HorizonDepthUpper < 30 & 29 < HorizonDepthLower, TextureCode, NA_integer_),
         Texture60 = if_else(HorizonDepthUpper < 60 & 59 < HorizonDepthLower, TextureCode, NA_integer_))
# Eff
soil.standards$OrdinalEffervescence <- as.integer(soil.standards$OrdinalEffervescence)
soil.standards <- soil.standards %>%
  mutate(Eff0 = if_else(HorizonDepthUpper == 0 | HorizonDepthUpper == 1, OrdinalEffervescence, NA_integer_),
         Eff15 = if_else(HorizonDepthUpper < 15 & 16 < HorizonDepthLower, OrdinalEffervescence, NA_integer_),
         Eff30 = if_else(HorizonDepthUpper < 30 & 31 < HorizonDepthLower, OrdinalEffervescence, NA_integer_),
         Eff60 = if_else(HorizonDepthUpper < 60 & 61 < HorizonDepthLower, OrdinalEffervescence, NA_integer_))
# Fragments
soil.standards$TotalFragments <- as.integer(soil.standards$TotalFragments)
soil.standards <- soil.standards %>%
  mutate(Frags0 = if_else(HorizonDepthUpper == 0 | HorizonDepthUpper == 1, TotalFragments, NA_integer_),
         Frags15 = if_else(HorizonDepthUpper < 15 & 14 < HorizonDepthLower, TotalFragments, NA_integer_),
         Frags30 = if_else(HorizonDepthUpper < 30 & 29 < HorizonDepthLower, TotalFragments, NA_integer_),
         Frags60 = if_else(HorizonDepthUpper < 60 & 59 < HorizonDepthLower, TotalFragments, NA_integer_))
# Extract depth of each soil pit
depth.restrict <- soil.data.table %>%
  group_by(PrimaryKey) %>%
  slice(which.max(HorizonDepthLower)) %>%
  select(PrimaryKey, Depth = HorizonDepthLower)
# Separate each variable type and collapse rows so there is a single row for each soil pit
clays <- soil.standards %>%
  left_join(depth.restrict) %>%
  select(PrimaryKey, Clay0:Clay60, Depth) %>%
  group_by(PrimaryKey) %>%
  summarise_each(funs(first(na.omit(.))))
effs <- soil.standards %>%
  left_join(depth.restrict) %>%
  select(PrimaryKey, Eff0:Eff60, Depth) %>%
  group_by(PrimaryKey) %>%
  summarise_each(funs(first(na.omit(.))))
frags <- soil.standards %>%
  left_join(depth.restrict) %>%
  select(PrimaryKey, Frags0:Frags60, Depth) %>%
  group_by(PrimaryKey) %>%
  summarise_each(funs(first(na.omit(.))))
textures <- soil.standards %>%
  left_join(depth.restrict) %>%
  select(PrimaryKey, Texture0:Texture60, Depth) %>%
  group_by(PrimaryKey) %>%
  summarise_each(funs(first(na.omit(.))))
# Rejoin collapsed variables
soil.standards <- clays %>%
  left_join(effs) %>%
  left_join(frags) %>%
  left_join(textures) 
# Save output to csv
write.csv(soil.standards, "soil.standards.csv")



# Create ordinal effervescence classes
soil.data.table <- mutate(soil.data.table, OrdinalEffervescence = ifelse(Effer == "NE", 1,
                                                               ifelse(Effer == "VS", 2,
                                                                      ifelse(Effer == "SL", 3,
                                                                             ifelse(Effer == "ST", 4, 
                                                                                    ifelse(Effer == "VE", 5, NA))))))
# Rank effervescence classes within each soil pit
soil.data.table <- soil.data.table[order(soil.data.table$PrimaryKey, soil.data.table$OrdinalEffervescence), ]
# Create a new dataframe of the horizon with the highest effervescence class for each soil pit
max.eff <- soil.data.table %>%
  group_by(PrimaryKey) %>%
  arrange(OrdinalEffervescence) %>%
  slice(which.max(OrdinalEffervescence)) %>%
  select(PrimaryKey, HZUpperMaxEff = HorizonDepthUpper, MaxEff = OrdinalEffervescence)
# Calculate the increase in effervescence within each soil pit
min.eff <- soil.data.table %>%
  group_by(PrimaryKey) %>%
  slice(which.min(OrdinalEffervescence)) %>%
  select(PrimaryKey, HZUpperMinEff = HorizonDepthUpper, MinEff = OrdinalEffervescence)
change.eff <- inner_join(min.eff, max.eff)
change.eff <- change.eff %>%
  mutate(EffChange = MaxEff - MinEff) %>%
  select(PrimaryKey, EffChange)
# Extract horizon with greatest fragment content for each soil pit
max.frags <- soil.data.table %>%
  group_by(PrimaryKey) %>%
  slice(which.max(TotalFragments)) %>%
  select(PrimaryKey, HZUpperMaxFrags = HorizonDepthUpper, MaxFrags = TotalFragments)
# Extract horizon with maximum clay for each plot
max.clay <- soil.data.table %>%
  select(PrimaryKey, HorizonDepthUpper, ClayEst, PercentClay)
max.clay <- mutate(max.clay, PercentClay = ifelse(is.na(PercentClay), ClayEst, PercentClay))
max.clay <- max.clay %>%
  group_by(PrimaryKey) %>%
  slice(which.max(PercentClay)) %>%
  select(PrimaryKey, HZUpperMaxClay = HorizonDepthUpper, MaxPercentClay = PercentClay)
# Extract percent surface clay for each soil pit
surface.clay <- soil.data.table %>%
  filter(HorizonNumber == 1) %>%
  select(PrimaryKey, ClayEst, PercentClay) %>%
  mutate(PercentClay = ifelse(is.na(PercentClay), ClayEst, PercentClay)) %>%
  select(PrimaryKey, SurfacePctClay = PercentClay)
# Extract surface texture
surface.texture <- soil.data.table %>%
  filter(HorizonNumber == 1) %>%
  select(PrimaryKey, Texture)


###### ESTIMATE AVAILABLE WATER HOLDING CAPACITY
# Jeb Williamson developed this code for an ecological site development project in Mongolia using similar monitoring data
# Code for calculating AWC, modified from Jeb Williamson's Mongolia ESD AWC Code
library(soiltexture)
# Create data points corresponding to all possible whole number combinations of percent clay, silt, and sand
cases <- expand.grid(1:100, 1:100)
colnames(cases) <- c("CLAY", "SILT")
cases$total <- cases$CLAY + cases$SILT
cases.sub <- cases[cases$total <= 100,]
cases.sub$SAND <- 100-cases.sub$total
textures <- cases.sub[c("CLAY", "SILT", "SAND")]
# Assign USDA texture class names to each point
class <- TT.points.in.classes(textures, "USDA.TT", "t")
# Determine which points lie at the boundary between classes and subset those not on a boundary
class.pos <- TT.points.in.classes(textures, "USDA.TT", "n")
class.edge <- apply(class.pos, 1, max)
texture.class <- data.frame(textures, class)
texture.class.sub <- texture.class[class.edge == 1,]
# Compute class midpoints
class.mean <- aggregate(texture.class.sub[c("CLAY", "SILT", "SAND")], by=list(texture.class.sub$class), mean)
class.mean.round <- round(class.mean[c("CLAY", "SILT", "SAND")])
# Plot texture triangle with class midpoints
TT.plot(NULL, class.mean[c("CLAY", "SILT", "SAND")], css.lab=c(main=c("Clay (%)", "Silt (%)", "Sand (%)")), lwd.lab = 1, cex=1, cex.main=0.9, cex.axis=0.7, cex.lab=0.9, pch=16, col="black", lwd.axis=1, class.sys="USDA.TT", class.lab.show="none", new.mar=c(2,1,1.5,1)) 
# Helper function
awc.wrapper <- function(series){
  s <- as.numeric(series[3])
  c <- as.numeric(series[1])
  return(awc(s,c))
}
# Function to compute awc
awc <- function(pctsand, pctclay){
  acoef <- exp(-4.396-0.0715*pctclay-0.000488*(pctsand^2)-0.00004285*(pctsand^2)*pctclay)
  bcoef <- -3.14-0.00222*(pctclay^2)-0.00003484*(pctsand^2)*pctclay
  sat <- 0.332-0.0007251*pctsand+0.1276*log10(pctclay)
  wp.raw <- (15.0/acoef)^(1.0/bcoef)
  fc.raw <- (0.333/acoef)^(1.0/bcoef)
  ksat.raw <- exp((12.012-0.0755*pctsand)+(-3.895+0.03671*pctsand-0.1103*pctclay+0.00087546*(pctclay^2))/sat)
  bd.raw <- (1-sat)*2.65
  awc.raw <- fc.raw - wp.raw
  return(c(wp.raw, fc.raw, ksat.raw, bd.raw, awc.raw))
}
# Compute awc
awc.results <- apply(class.mean.round, 1, awc.wrapper)
# Format results
awc.results.t <- t(awc.results)
colnames(awc.results.t) <- c("wiltpt", "fieldc", "ksat", "bulkd", "awc")
texture.class.mp <- data.frame(class.mean[1], class.mean.round)
texture.class.awc <- data.frame(texture.class.mp, awc.results.t)
###### End Jeb's Code
# Calculate AWC for each horizon based on texture
AWC.percents <- soil.data.table
AWC.percents <- mutate(AWC.percents, AWCEst= ifelse(Texture=="COS" | Texture=="S", 0.07245468,
                                                    ifelse(Texture=="LCOS" | Texture=="LFS" | Texture=="LS", 0.08487086,
                                                           ifelse(Texture=="SC", 0.09573519,
                                                                  ifelse(Texture=="SCL", 0.09654914,
                                                                         ifelse(Texture=="COSL" | Texture=="FSL" | Texture=="SL" | Texture=="VFSL", 0.10670923,
                                                                                ifelse(Texture=="C", 0.12658014,
                                                                                       ifelse(Texture=="L", 0.13663598,
                                                                                              ifelse(Texture=="CL", 0.13870157,
                                                                                                     ifelse(Texture=="SIC", 0.16242865,
                                                                                                            ifelse(Texture=="SICL", 0.17362045,
                                                                                                                   ifelse(Texture=="SIL", 0.1797128, NA))))))))))))
AWC.percents <- AWC.percents %>%
  select(PrimaryKey, HorizonDepthUpper, AWCEst)
# Correct for fragments
all.frags <- soil.data.table %>%
  group_by(PrimaryKey) %>%
  mutate(HZDepth = HorizonDepthLower - HorizonDepthUpper) %>%
  mutate(HZDepthCorrected = HZDepth - (TotalFragments / 100)) %>%
  select(PrimaryKey, HorizonDepthUpper, Texture, TotalFragments, HZDepth, HZDepthCorrected)
AWC.percents <- full_join(all.frags, AWC.percents)
# Use equations 1 and 2 from Mongolia ESD AWC code to calculate a sum of AWC for each plot
AWC.percents <- mutate(AWC.percents, AWCTC = AWCEst * HZDepth * (1-(TotalFragments/100)))
AWC.final <- aggregate(AWC.percents$AWCTC, by=list(PrimaryKey=AWC.percents$PrimaryKey), FUN=sum)
names(AWC.final)[names(AWC.final)=="x"] <- "AWC"
write.table(AWC.final, "AWC.final.csv")


###### ESTIMATING PARTICLE SIZE CLASSES FOR SOIL PITS
# Keep desired variables
particle.size.calc <- soil.data.table %>%
  select(PrimaryKey, HorizonDepthUpper, HorizonDepthLower, PercentClay,
                             SandEst, TotalFragments) %>%
  left_join(depth.restrict)
# Check for missing data that will interfere with calculations
# Fill in if known/can be estimated, otherwise omit
missingdatacheck <- particle.size.calc[rowSums(is.na(particle.size.calc)) > 0, ]
particle.size.calc <- na.omit(particle.size.calc)
# Calculate horizon thickness
particle.size.calc <- mutate(particle.size.calc, HorizonThickness = HorizonDepthLower - HorizonDepthUpper)
# Multiply clay, sand, rock by horizon thickness
particle.size.calc <- mutate(particle.size.calc, ClayMult = PercentClay * HorizonThickness,
                             SandMult = SandEst * HorizonThickness,
                             FragMult = TotalFragments * HorizonThickness)
# Sum these values
particle.size.calc <- particle.size.calc %>%
  dplyr::group_by(PrimaryKey) %>%
  dplyr::mutate(ClaySum = sum(ClayMult),
                SandSum = sum(SandMult),
                FragSum = sum(FragMult)) %>%
  dplyr::mutate(WeightedClay = ClaySum/Depth,
                WeightedSand = SandSum/Depth,
                WeightedFrags = FragSum/Depth)
# Round up to whole number
particle.size.calc[15:17] <- round(particle.size.calc[15:17], 0)
# Subset to important variables, and collapse...we want just one value per plot
particle.size.calc <- select(particle.size.calc, PrimaryKey, Depth, WeightedClay:WeightedFrags)
particle.size.calc <- distinct(particle.size.calc)
# Assign to particle size classes
particle.size.calc <- particle.size.calc %>%
  mutate(PSC = ifelse(WeightedFrags > 34 & WeightedSand > 44 & WeightedClay < 21, "sandy-skeletal",
                      ifelse(WeightedFrags > 34 & WeightedClay > 34, "clayey-skeletal",
                             ifelse(WeightedFrags > 34 & WeightedClay < 35, "loamy-skeletal",
                                    ifelse(WeightedFrags < 35 & Depth < 51 & WeightedSand > 44 & WeightedClay < 21, "sandy",
                                           ifelse(WeightedFrags < 35 & Depth < 51 & WeightedClay > 34, "clayey",
                                                  ifelse(WeightedFrags < 35 & Depth < 51 & WeightedClay < 35, "loamy",
                                                         ifelse(WeightedFrags < 35 & Depth > 50 & WeightedSand > 40 & WeightedClay < 21, "sandy",
                                                                ifelse(WeightedFrags < 35 & Depth > 50 & WeightedClay > 34 & WeightedClay < 60, "fine",
                                                                       ifelse(WeightedFrags < 35 & Depth > 50 & WeightedClay > 59, "very-fine",
                                                                              ifelse(WeightedFrags < 35 & Depth > 50 & WeightedClay < 35 & WeightedClay > 17 & WeightedSand < 15, "fine-silty",
                                                                                     ifelse(WeightedFrags < 35 & Depth > 50 & WeightedClay < 35 & WeightedClay > 17 & WeightedSand > 14, "fine-loamy",
                                                                                            ifelse(WeightedFrags < 35 & Depth > 50 & WeightedClay < 18 & WeightedSand > 15, "coarse-loamy",
                                                                                                   ifelse(WeightedFrags < 35 & Depth > 50 & WeightedClay < 18 & WeightedSand < 15, "coarse-silty", NA))))))))))))))
# Assign simple PSCs
particle.size.calc <- particle.size.calc %>%
  mutate(PSC.ESD = ifelse(WeightedClay < 16 & WeightedSand > 69, "sandy",
                          ifelse(WeightedClay < 36 & WeightedSand < 70, "loamy",
                                 ifelse(WeightedClay > 35, "clayey", "unclassified"))))


particle.size.calc <- particle.size.calc %>%
  mutate(PSC.NRCS = ifelse(WeightedClay > 35 & WeightedClay < 61, "clayey fine",
                           ifelse(WeightedClay > 60, "clayey very-fine",
                                  ifelse(WeightedClay > 17 & WeightedClay < 36 & WeightedSand > 14, "fine-loamy",
                                         ifelse(WeightedClay > 17 & WeightedClay < 36 & WeightedSand < 15, "fine-silty",
                                                ifelse(WeightedClay < 18 & WeightedSand < 15, "course-silty",
                                                       ifelse(WeightedClay < 18 & WeightedSand > 15, "coarse-loamy",
                                                              ifelse(WeightedClay < 14 & WeightedSand > 69, "sandy", "unclassified"))))))))




table(particle.size.calc$PSC.NRCS)

# Are any plots missing an assignment (classified to NA)? If so, why?
missingdatacheck <- filter(particle.size.calc, is.na(PSC))
# Bring sandy PSCs over from psc
particle.size.calc <- dplyr::mutate(particle.size.calc, PSCS.COMB = ifelse(PSC == "sandy" |
                                                                             PSC == "sandy-skeletal",
                                                                           "sandy", PSC.ESD))
# Just save selected variables
pscs <- select(particle.size.calc, PrimaryKey, PSC, PSC.NRCS, PSC.ESD)


# Write to csv
write.csv(pscs, "pscs.csv")


###### JOIN WITH DIGITAL SOIL MAP DATA
# These values were extracted from digital soil map raster layers to point locations in ArcMap and saved to a csv
# SoilGrids raster layers from https://maps.isric.org/
soilgrids <- read.csv("soil.grids.extract.csv")
soilgrids <- select(soilgrids, -X)
# Divide values by 10 to convert to pH values 
soilgrids$PH_30cm <- soilgrids$PH_30cm/10

###### JOIN SOILS VARIABLES TOGETHER
# Table will have one row per soil pit
soil.variables.joined <- soil.standards %>%
  left_join(surface.clay) %>%
  left_join(max.eff) %>%
  left_join(max.frags) %>%
  left_join(max.clay) %>%
  left_join(depth.restrict) %>%
  left_join(change.eff) %>%
  left_join(AWC.final) %>%
  left_joint(soilgrids) %>%
  left_join(pscs)
# Save table to csv
write.csv(soil.variables.joined, "soil.variables.joined.csv")
