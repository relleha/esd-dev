# This script takes plot site data, soil data, and cover indicator data and joins them into a single table
# that will be used for subsequent analysis
# definestudyarea.R, soilbuild.R, coverbuild.R should have already been run
# This script joins the outputs generated from those scripts
# The outputs from those scripts were saved as csvs, so they can be imported and joined as well 


# Set working directory
# setwd("C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables")
setwd("C:\\Users\\aheller\\Documents\\Analysis\\ESD-DEV-TOOL\\Tables")

# Install/load
library(tidyverse)

# Build analysis table
analysis.table <- site.data.table %>%
  left_join(soil.variables.joined) %>%
  left_join(cover.indicators)

# Run some data checks/QC on analysis table
analysis.table <- distinct(analysis.table)

# Number of plots should match what is expected; if not, why not?
unique(analysis.table$PrimaryKey)

# Look for missing data
missingdatacheck <- analysis.table[rowSums(is.na(analysis.table)) > 0, ]

# This particular subset of plots has some missing data - in particular, soil and site data
# This should be filled in where possible to reduce NAs
# The following multivariate workflow uses methods that will not process NA values
# Plots with missing data that cannot be extrapolated will have to be omitted from the dataset prior to running workflow
# Currently, the standardized soil depth values have NAs when the soil pit is less than 60 cm in depth
# One could add a numeric value that would not be possible (e.g. 99999) to reduce NAs; but this obviously will affect any numeric analyses

# Save as csv
write.csv(analysis.table, "analysis.table.csv")