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

# Give each row an ID column (rownumber)
analysis.table <- mutate(analysis.table, ID = rownames(analysis.table))

# Run some data checks/QC on analysis table
analysis.table <- distinct(analysis.table)

# Number of plots should match what is expected; if not, why not?
unique(analysis.table$PrimaryKey)

# How much missing data is there?
missingdatacheck <- analysis.table[rowSums(is.na(analysis.table)) > 0, ]
# The multivariate analyses in the workflow will not process NA values
# Plots with missing data that cannot be extrapolated will have to be omitted from the dataset 
# prior to running workflow
# Some missing data can be extrapolated and filled in - some can't

# Count columns with a lot of NAs
na_count <-sapply(analysis.table, function(y) sum(length(which(is.na(y)))))
na_count <- data.frame(na_count)
na_count <- arrange(na_count, descending = TRUE)
# Replace NAs where possible

# Two plots, WINTER-146 and STONE-291, don't have species richness or LPI data associated with them
# Or, for some reason terradactyl can't pull the data associated with them
# Half of the LMF don't have soil pits attached to them
# Also, the targeted pre-treatment points don't have soil pits
# Guadalupe Bowl 04 is missing texture at H1


# Currently, the standardized soil depth values have NAs when the soil pit is less than 60 cm in depth
# One could add a numeric value that would not be possible (e.g. 99) to reduce NAs
# This obviously will affect any numeric analyses and needs to be noted
# Make sure column numbers are correct
names(analysis.table)
analysis.table[, 22:38][is.na(analysis.table[, 22:38])] <- 99

# Check for NAs after modifications
# Count columns with a lot of NAs
na_count <-sapply(analysis.table, function(y) sum(length(which(is.na(y)))))
na_count <- data.frame(na_count)
na_count <- arrange(na_count, descending = TRUE)

# Save as csv
write.csv(analysis.table, "analysis.table.csv")


