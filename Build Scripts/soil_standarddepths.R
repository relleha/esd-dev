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

# Taken from analysis table script, ordinal eff
soil.data <- mutate(soil.data, OrdinalEffervescence = ifelse(Effer == "NE", 1,
                                                               ifelse(Effer == "VS", 2,
                                                                      ifelse(Effer == "SL", 3,
                                                                             ifelse(Effer == "ST", 4, 
                                                                                    ifelse(Effer == "VE", 5, NA))))))
# Rank effervescence classes within each soil pit


# Sarah's suggestion
# data %>% dplyr::mutate(clay15 = dplyr::case_when( 15 %in% c(upper_depth:lowerdepth) ~ clay_value, TRUE ~)

# Creating an integer vector for use in else
soil.data$HorizonDepthLower <- as.integer(soil.data$HorizonDepthLower)
soil.data$HorizonDepthUpper <- as.integer(soil.data$HorizonDepthUpper)

soil.data <- as.data.frame(soil.data)

# Clay
soil.data <- soil.data %>%
  mutate(Clay0 = if_else(HorizonDepthUpper == 0, PercentClay, NA_integer_),
        Clay15 = if_else(HorizonDepthUpper < 15 & 16 < HorizonDepthLower, PercentClay, NA_integer_),
        Clay30 = if_else(HorizonDepthUpper < 30 & 31 < HorizonDepthLower, PercentClay, NA_integer_),
        Clay60 = if_else(HorizonDepthUpper < 60 & 61 < HorizonDepthLower, PercentClay, NA_integer_))

# Texture
soil.data <- soil.data %>%
  mutate(Texture0 = if_else(HorizonDepthUpper == 0, Texture, as.factor(NA)),
         Texture15 = if_else(HorizonDepthUpper < 15 & 16 < HorizonDepthLower, Texture, as.factor(NA)),
         Texture30 = if_else(HorizonDepthUpper < 30 & 31 < HorizonDepthLower, Texture, as.factor(NA)),
         Texture60 = if_else(HorizonDepthUpper < 60 & 61 < HorizonDepthLower, Texture, as.factor(NA)))

# Eff
soil.data$OrdinalEffervescence <- as.integer(soil.data$OrdinalEffervescence)
soil.data <- soil.data %>%
  mutate(Eff0 = if_else(HorizonDepthUpper == 0, OrdinalEffervescence, NA_integer_),
         Eff15 = if_else(HorizonDepthUpper < 15 & 15 < HorizonDepthLower, OrdinalEffervescence, NA_integer_),
         Eff30 = if_else(HorizonDepthUpper < 30 & 30 < HorizonDepthLower, OrdinalEffervescence, NA_integer_),
         Eff60 = if_else(HorizonDepthUpper < 60 & 60 < HorizonDepthLower, OrdinalEffervescence, NA_integer_))

# Fragments
soil.data$TotalFragments <- as.integer(soil.data$TotalFragments)
soil.data <- soil.data %>%
  mutate(Frags0 = if_else(HorizonDepthUpper == 0, TotalFragments, NA_integer_),
         Frags15 = if_else(HorizonDepthUpper < 15 & 15 < HorizonDepthLower, TotalFragments, NA_integer_),
         Frags30 = if_else(HorizonDepthUpper < 30 & 30 < HorizonDepthLower, TotalFragments, NA_integer_),
         Frags60 = if_else(HorizonDepthUpper < 60 & 60 < HorizonDepthLower, TotalFragments, NA_integer_))


# Reorganize variables
names(soil.data)
soil.data <- select(soil.data, PrimaryKey, HorizonDepthUpper, HorizonDepthLower, Clay0, Clay15, Clay30, Clay60,
                    Texture:OrdinalEffervescence)

# Collapse rows
# Subset to new variables
names(soil.data)
soil.data.newvars <- select(soil.data, PrimaryKey, Clay0:Clay60, Texture0:Frags60)

soil.data.newvars <- soil.data.newvars %>%
  group_by(PrimaryKey) %>%
  summarise_each(funs(first(.[!is.na(.)])))


df %>%
  group_by(name) %>%
  summarise_each(funs(first(.[!is.na(.)])))




temp <- filter(soil.data, PrimaryKey == "14061310120928432014-09-01")
