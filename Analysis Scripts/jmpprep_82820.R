# Prepping tables for jmp
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")


library(tidyverse)
library(vegan)
library(cluster)

# read in "old" highmems

high.mems.old <- read.csv("highmems.gen.march2020.csv")

high.mems.old <- left_join(high.mems.old, soil.data.newvars)

write.csv(high.mems.old, "highmems.gen.march2020.csv")
