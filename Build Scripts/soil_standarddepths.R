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


# Sarah's suggestion
# data %>% dplyr::mutate(clay15 = dplyr::case_when( 15 %in% c(upper_depth:lowerdepth) ~ clay_value, TRUE ~)

# Creating an integer vector for use in ifelse
soil.data$HorizonDepthLower <- as.integer(soil.data$HorizonDepthLower)
soil.data$HorizonDepthUpper <- as.integer(soil.data$HorizonDepthUpper)


# Clay
soil.data <- soil.data %>%
  mutate(Clay0 = if_else(HorizonDepthUpper == 0, PercentClay, NA_integer_),
        Clay15 = if_else(HorizonDepthUpper < 15 & 16 < HorizonDepthLower, PercentClay, NA_integer_),
        Clay30 = if_else(HorizonDepthUpper < 30 & 31 < HorizonDepthLower, PercentClay, NA_integer_),
        Clay60 = if_else(HorizonDepthUpper < 60 & 61 < HorizonDepthLower, PercentClay, NA_integer_))

# Texture
soil.data$Texture <- as.character(soil.data$Texture)
soil.data <- soil.data %>%
  mutate(Texture0 = if_else(HorizonDepthUpper == 0, Texture, "NA"),
         Texture15 = if_else(HorizonDepthUpper < 15 & 16 < HorizonDepthLower, Texture, "NA"),
         Texture30 = if_else(HorizonDepthUpper < 30 & 31 < HorizonDepthLower, Texture, "NA"),
         Texture60 = if_else(HorizonDepthUpper < 60 & 61 < HorizonDepthLower, Texture, "NA"))

# Eff
soil.data$OrdinalEffervescence <- as.integer(soil.data$OrdinalEffervescence)
soil.data <- soil.data %>%
  mutate(Eff0 = if_else(HorizonDepthUpper == 0, OrdinalEffervescence, NA_integer_),
         Eff15 = if_else(HorizonDepthUpper < 15 & 16 < HorizonDepthLower, OrdinalEffervescence, NA_integer_),
         Eff30 = if_else(HorizonDepthUpper < 30 & 31 < HorizonDepthLower, OrdinalEffervescence, NA_integer_),
         Eff60 = if_else(HorizonDepthUpper < 60 & 61 < HorizonDepthLower, OrdinalEffervescence, NA_integer_))

# Fragments
soil.data$TotalFragments <- as.integer(soil.data$TotalFragments)
soil.data <- soil.data %>%
  mutate(Frags0 = if_else(HorizonDepthUpper == 0, TotalFragments, NA_integer_),
         Frags15 = if_else(HorizonDepthUpper < 15 & 16 < HorizonDepthLower, TotalFragments, NA_integer_),
         Frags30 = if_else(HorizonDepthUpper < 30 & 31 < HorizonDepthLower, TotalFragments, NA_integer_),
         Frags60 = if_else(HorizonDepthUpper < 60 & 61 < HorizonDepthLower, TotalFragments, NA_integer_))

# Sand estimate
soil.data <- soil.data %>%
  mutate(SandEst0 = if_else(HorizonDepthUpper == 0, SandEst, NA_integer_),
         SandEst15 = if_else(HorizonDepthUpper < 15 & 16 < HorizonDepthLower, SandEst, NA_integer_),
         SandEst30 = if_else(HorizonDepthUpper < 30 & 31 < HorizonDepthLower, SandEst, NA_integer_),
         SandEst60 = if_else(HorizonDepthUpper < 60 & 61 < HorizonDepthLower, SandEst, NA_integer_))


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

# Code for shallow soils









soil.data.newvars <- soil.data.newvars %>%
  group_by(PrimaryKey) %>%
  summarise_each(funs(first(na.omit(.))))

# Not sure why so few textures are returned at depths > 15

# Code for rock at lower depths when pits are shallow
depths <- select(analysis.table, PrimaryKey, Depth)

soil.data.newvars <- inner_join(soil.data.newvars, depths, by = "PrimaryKey")

names(soil.data.newvars)
soil.data.newvars <- soil.data.newvars %>%
  mutate(Clay15 = ifelse(Depth < 15, "R", Clay15)) %>%
  mutate(Clay30 = ifelse(Depth < 30, "R", Clay30)) %>%
  mutate(Clay60 = ifelse(Depth < 60, "R", Clay60))