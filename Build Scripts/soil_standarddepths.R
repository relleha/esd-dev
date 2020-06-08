# Need to extrapolate soil variables across standard depths
# Would like to do 0, 15, 30, 60

# June 8, 2020

# Set working directory
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")

# Read in packages
library(tidyverse)

# Read in soil data table
soil.data <- read.csv("soil.data.table.csv")
# Read in analysis table 
analysis.table <- read.csv("analysis.table.assigned.csv")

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

# Using ifelse and mutate
soil.data <- soil.data %>%
  mutate(eff15cm = ifelse(HorizonDepthUpper ))




# Can use dplyr mutate to add a field with casewhen that when depth >=15 and < 30 
# Could build a vector 
# c(upperdepth:lowerdepth)