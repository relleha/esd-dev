# Building the soil data table

# Assumes study area has been defined with terradactyl

library(sf)
library(tidyverse)
library(plyr)
library(dplyr)

#### #### #### #### #### #### #### #### #### #### 

#  Read in tblSoilPitHorizons from TerrADat
tdat.soilpithorizons <- sf::st_read(dsn = source.dsn, layer = "tblSoilPitHorizons")

# Subset to study area
tdat.soils.study <- merge(tdat.soilpithorizons, tdat.study.PK)

# Check that the number of plots subsetted matches what is expected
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

# Run QC for PercentClay values that don't match the assigned texture class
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

# Replace incorrect PercentClay with NA (these horizons will have a ClayEst instead of PercentClay)
tdat.soils.study$PercentClay <- ifelse(tdat.soils.study$ClayQC %in% c('No', NA), NA, tdat.soils.study$PercentClay)

# Remove QC column from tdat.soils.study
tdat.soils.study <- tdat.soils.study %>%
  select(-ClayQC)



# QC for horizon modifiers
tdat.soils.study$GR_Vol <- as.numeric(as.character(tdat.soils.study$GR_Vol))
tdat.soils.study$CB_Vol <- as.numeric(as.character(tdat.soils.study$CB_Vol))
tdat.soils.study$ST_Vol <- as.numeric(as.character(tdat.soils.study$ST_Vol))
tdat.soils.study$GR_Vol[is.na(tdat.soils.study$GR_Vol)] <- 0
tdat.soils.study$CB_Vol[is.na(tdat.soils.study$CB_Vol)] <- 0
tdat.soils.study$ST_Vol[is.na(tdat.soils.study$ST_Vol)] <- 0

tdat.soils.study <- mutate(tdat.soils.study, TextureModifier = ifelse(GR_Vol > CB_Vol & GR_Vol > ST_Vol & GR_Vol > 14 & GR_Vol < 35, "GR",
                                                                      ifelse(GR_Vol > CB_Vol & GR_Vol > ST_Vol & GR_Vol > 34 & GR_Vol < 61, "VGR",
                                                                             ifelse(GR_Vol > CB_Vol & GR_Vol > ST_Vol & GR_Vol > 60 & GR_Vol < 91, "XGR",
                                                                                    ifelse(CB_Vol > GR_Vol | CB_Vol == GR_Vol & CB_Vol > ST_Vol & CB_Vol > 14 & CB_Vol < 35, "CB",
                                                                                           ifelse(CB_Vol > GR_Vol | CB_Vol == GR_Vol & CB_Vol > ST_Vol & CB_Vol > 34 & CB_Vol < 61, "VCB",
                                                                                                  ifelse(CB_Vol > GR_Vol | CB_Vol == GR_Vol & CB_Vol > ST_Vol & CB_Vol > 60 & CB_Vol < 91, "XCB",
                                                                                                         ifelse(ST_Vol > GR_Vol | ST_Vol == GR_Vol & ST_Vol > CB_Vol | ST_Vol == CB_Vol & ST_Vol > 14 & ST_Vol < 35, "ST",
                                                                                                                ifelse(ST_Vol > GR_Vol | ST_Vol == GR_Vol & ST_Vol > CB_Vol | ST_Vol == CB_Vol & ST_Vol > 34 & ST_Vol < 61, "VST",
                                                                                                                       ifelse(ST_Vol > GR_Vol | ST_Vol == GR_Vol & ST_Vol > CB_Vol | ST_Vol == CB_Vol & ST_Vol > 60 & ST_Vol < 91, "XST", NA))))))))))


tdat.soils.study <- mutate(tdat.soils.study, TextureModifier = ifelse(is.na(TextureModifier) & TotalFragments > 14 & TotalFragments < 35, "Fr", 
                                                                      ifelse(is.na(TextureModifier) & TotalFragments > 34 & TotalFragments < 61, "VFr",
                                                                             ifelse(is.na(TextureModifier) & TotalFragments > 60 & TotalFragments < 91, "XFr", TextureModifier))))



#### #### #### #### #### #### #### #### #### #### #### 

# Read in LMF soils data from SOILHORIZON table
lmfsoilpithorizons <- sf::st_read(dsn = source.dsn, layer="SOILHORIZON")

# Subset to study area
lmf.soils.study <- merge(lmfsoilpithorizons, lmf.study.PK)

# Check that the number of plots subsetted matches what you expect
length(unique(lmf.soils.study$PrimaryKey))

# Clean data to remove unnecessary variables (double check column numbers to make sure they match before running)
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

# Add a column to approximate horizon depth upper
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

# Add fields to the LMF soils table to match tdat.soils.study, in order to use rbind function 
lmf.soils.study$PercentClay <- NA
lmf.soils.study$TotalFragments <- NA
lmf.soils.study$GR_Vol <- NA
lmf.soils.study$CB_Vol <- NA
lmf.soils.study$ST_Vol <- NA
lmf.soils.study$ESD_Hue <- NA
lmf.soils.study$ESD_Value <- NA
lmf.soils.study$ESD_Chroma <- NA
lmf.soils.study$ESD_Color <- NA

# Add fields to the TDAT soils table to match lmf.soils.study, in order to use rbind function
tdat.soils.study$TotalFragmentsEst <- NA
tdat.soils.study <- select(tdat.soils.study, -Modifier)

# Do variables match?
names(tdat.soils.study)
names(lmf.soils.study)


# Merge tables vertically
soil.data.table <- rbind(tdat.soils.study, lmf.soils.study)


# Add percent clay estimate using midpoint value of texture class
# Values are taken from the texture.class.awc dataframe generated by running Jeb's AWC code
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
# Values are taken from the texture.class.awc dataframe generated by running Jeb's AWC code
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
# Bring values from TotalFragmentsEst into TotalFragments
soil.data.table$TotalFragments[is.na(soil.data.table$TotalFragments)] <- soil.data.table$TotalFragmentsEst[is.na(soil.data.table$TotalFragments)]
# Bring ClayEst into PercentClay
soil.data.table$PercentClay[is.na(soil.data.table$PercentClay)] <- soil.data.table$ClayEst[is.na(soil.data.table$PercentClay)]

# Check that the number of plots in the final soils table matches what is expected
length(unique(soil.data.table$PrimaryKey))

# Write to table
write.csv (soil.data.table, "soil.data.table.csv")


