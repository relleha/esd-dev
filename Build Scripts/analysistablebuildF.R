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

# Use "N" to indicate no treatment in treatment columns
names(analysis.table)
analysis.table[, 158:161][is.na(analysis.table[, 158:161])] <- "N"

# Currently, the standardized soil depth values have NAs when the soil pit is less than 60 cm in depth
# One could add a numeric value that would not be possible (e.g. 99) to reduce NAs
# This obviously will affect any numeric analyses and needs to be noted
analysis.table[, 17:33][is.na(analysis.table[, 17:33])] <- 99

# Save as csv
write.csv(analysis.table, "analysis.table.csv")
