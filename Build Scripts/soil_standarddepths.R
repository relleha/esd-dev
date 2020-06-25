# Need to extrapolate soil variables across standard depths
# Would like to do 0, 15, 30, 60

# June 8, 2020

# Set working directory
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")

# Read in packages
library(tidyverse)

# Read in soil data table
soil.data <- read.csv("soil.data.table.csv")
soil.data <- select(soil.data, -X)
# Read in analysis table 
analysis.table <- read.csv("analysis.table.assigned.csv")
analysis.table <- select(analysis.table, -X)

# See existing variables
names(soil.data)
names(analysis.table)

# Taken from analysis table script, transform effervescence classes
soil.data <- mutate(soil.data, OrdinalEffervescence = ifelse(Effer == "NE", 1,
                                                               ifelse(Effer == "VS", 2,
                                                                      ifelse(Effer == "SL", 3,
                                                                             ifelse(Effer == "ST", 4, 
                                                                                    ifelse(Effer == "VE", 5, NA))))))

# Numeric texture classes
Texture <- unique(soil.data$Texture)
n <- c(1:17, "NA")
texturekey <- data.frame(Texture, n)
soil.data <- left_join(soil.data, texturekey)


# Creating an integer vector for use in ifelse
soil.data$HorizonDepthLower <- as.integer(soil.data$HorizonDepthLower)
soil.data$HorizonDepthUpper <- as.integer(soil.data$HorizonDepthUpper)


# Clay
soil.data <- soil.data %>%
  mutate(Clay0 = if_else(HorizonDepthUpper == 0 | HorizonDepthUpper == 1, PercentClay, NA_integer_),
        Clay15 = if_else(HorizonDepthUpper < 15 & 14 < HorizonDepthLower, PercentClay, NA_integer_),
        Clay30 = if_else(HorizonDepthUpper < 30 & 29 < HorizonDepthLower, PercentClay, NA_integer_),
        Clay60 = if_else(HorizonDepthUpper < 60 & 59 < HorizonDepthLower, PercentClay, NA_integer_))

# Texture
names(soil.data)
soil.data <- select(soil.data, PrimaryKey:HorizonDepthUpper, TextureCode = n, Texture:OrdinalEffervescence,
                    Clay0:Clay60)
soil.data$TextureCode <- as.integer(soil.data$TextureCode)
soil.data <- soil.data %>%
  mutate(Texture0 = if_else(HorizonDepthUpper == 0 | HorizonDepthUpper == 1, TextureCode, NA_integer_),
         Texture15 = if_else(HorizonDepthUpper < 15 & 14 < HorizonDepthLower, TextureCode, NA_integer_),
         Texture30 = if_else(HorizonDepthUpper < 30 & 29 < HorizonDepthLower, TextureCode, NA_integer_),
         Texture60 = if_else(HorizonDepthUpper < 60 & 59 < HorizonDepthLower, TextureCode, NA_integer_))

# Eff
soil.data$OrdinalEffervescence <- as.integer(soil.data$OrdinalEffervescence)
soil.data <- soil.data %>%
  mutate(Eff0 = if_else(HorizonDepthUpper == 0 | HorizonDepthUpper == 1, OrdinalEffervescence, NA_integer_),
         Eff15 = if_else(HorizonDepthUpper < 15 & 16 < HorizonDepthLower, OrdinalEffervescence, NA_integer_),
         Eff30 = if_else(HorizonDepthUpper < 30 & 31 < HorizonDepthLower, OrdinalEffervescence, NA_integer_),
         Eff60 = if_else(HorizonDepthUpper < 60 & 61 < HorizonDepthLower, OrdinalEffervescence, NA_integer_))

# Fragments
soil.data$TotalFragments <- as.integer(soil.data$TotalFragments)
soil.data <- soil.data %>%
  mutate(Frags0 = if_else(HorizonDepthUpper == 0 | HorizonDepthUpper == 1, TotalFragments, NA_integer_),
         Frags15 = if_else(HorizonDepthUpper < 15 & 14 < HorizonDepthLower, TotalFragments, NA_integer_),
         Frags30 = if_else(HorizonDepthUpper < 30 & 29 < HorizonDepthLower, TotalFragments, NA_integer_),
         Frags60 = if_else(HorizonDepthUpper < 60 & 59 < HorizonDepthLower, TotalFragments, NA_integer_))

# Sand estimate
soil.data <- soil.data %>%
  mutate(SandEst0 = if_else(HorizonDepthUpper == 0 | HorizonDepthUpper == 1, SandEst, NA_integer_),
         SandEst15 = if_else(HorizonDepthUpper < 15 & 14 < HorizonDepthLower, SandEst, NA_integer_),
         SandEst30 = if_else(HorizonDepthUpper < 30 & 29 < HorizonDepthLower, SandEst, NA_integer_),
         SandEst60 = if_else(HorizonDepthUpper < 60 & 59 < HorizonDepthLower, SandEst, NA_integer_))


# Reorganize variables
names(soil.data)
soil.data <- select(soil.data, PrimaryKey, HorizonDepthUpper, HorizonDepthLower, Clay0:SandEst60, 
                    Texture:OrdinalEffervescence)

# Collapse rows
# Subset to new variables
names(soil.data)
soil.data.newvars <- select(soil.data, PrimaryKey, Clay0:SandEst60)

# Join with depths
depths <- select(analysis.table, PrimaryKey, Depth)

soil.data.newvars <- inner_join(soil.data.newvars, depths, by = "PrimaryKey")

# Code for shallow soils, within variable types
# Not sure why there is an issue with texture...most plots missing values for > 15 depths after aggregation
# This happens when textures are character types and when they are factors
# Might have to generate numeric code key for soil textures and use these instead? 
clays <- select(soil.data.newvars, PrimaryKey, Clay0:Clay60, Depth)
clays <- clays %>%
  group_by(PrimaryKey) %>%
  summarise_each(funs(first(na.omit(.))))

clays <- clays %>%
  mutate(Clay30 = ifelse(Depth < 30, 9999, Clay30),
         Clay60 = ifelse(Depth < 60, 999, Clay60))


# Sand
sands <- select(soil.data.newvars, PrimaryKey, SandEst0:SandEst60, Depth)
sands <- sands %>%
  group_by(PrimaryKey) %>%
  summarise_each(funs(first(na.omit(.))))

sands <- sands %>%
  mutate(SandEst30 = ifelse(Depth < 30, 9999, SandEst30),
         SandEst60 = ifelse(Depth < 60, 999, SandEst60))


#  Effervescence
effs <- select(soil.data.newvars, PrimaryKey, Eff0:Eff60, Depth)
effs <- effs %>%
  group_by(PrimaryKey) %>%
  summarise_each(funs(first(na.omit(.))))

effs <- effs %>%
  mutate(Eff30 = ifelse(Depth < 30, 9999, Eff30),
         Eff60 = ifelse(Depth < 60, 999, Eff60))

# Frags
frags <- select(soil.data.newvars, PrimaryKey, Frags0:Frags60, Depth)
frags <- frags %>%
  group_by(PrimaryKey) %>%
  summarise_each(funs(first(na.omit(.))))

frags <- frags %>%
  mutate(Frags30 = ifelse(Depth < 30, 9999, Frags30),
         Frags60 = ifelse(Depth < 60, 999, Frags60))

# Textures
texts <- select(soil.data.newvars, PrimaryKey, Texture0:Texture60, Depth)
texts <- texts %>%
  group_by(PrimaryKey) %>%
  summarise_each(funs(first(na.omit(.))))

texts <- texts %>%
  mutate(Texture30 = ifelse(Depth < 30, 9999, Texture30),
         Texture60 = ifelse(Depth < 60, 999, Texture60))



# Rejoin collapsed variables
# When full eff table is used, and nas omitted, 213 reduced to 156
# When eff is excluded, or only eff0 included, reduces to 212
soil.data.newvars <- clays %>%
  left_join(sands) %>%
  left_join(effs) %>%
  left_join(frags) %>%
  left_join(texts) %>%
  select(-Eff15, -Eff30, -Eff60)

soil.data.newvars <- na.omit(soil.data.newvars)
str(soil.data.newvars)
soil.data.newvars$Clay30 <- as.numeric(soil.data.newvars$Clay30)
soil.data.newvars$Clay60 <- as.numeric(soil.data.newvars$Clay60)
soil.data.newvars$SandEst30 <- as.numeric(soil.data.newvars$SandEst30)
soil.data.newvars$SandEst60 <- as.numeric(soil.data.newvars$SandEst60)

write.csv(soil.data.newvars, "soil.data.newvars.csv")

# Join to analysis table
analysis.table <- left_join(soil.data.newvars, analysis.table)
