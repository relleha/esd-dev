# This script uses the analysis.table file generated from LMF and AIM data to establish vegetation community 
# modal concepts using fuzzy cluster analysis and ordination. 

# Set working directory and load packages
setwd("C:\\Users\\aheller\\Documents\\Analysis\\esd-dev\\Tables")



# Read in analysis.table, if not loaded
analysis.table <- read.csv("analysis.table.csv")
analysis.table <- select(analysis.table, -X)


high.mems <- read.csv("highmems.csv")

# Modify standard depths
high.mems <- high.mems %>%
  dplyr::mutate_at(.vars = vars(Clay0:Texture60),
                   ~na_if(., 99))



unique(high.mems$PSC)

pscs <- read.csv("pscs.csv")

high.mems <- left_join(high.mems, pscs)
high.mems <- select(high.mems, -X)
write.csv(high.mems, "high.mems.12022.csv")
