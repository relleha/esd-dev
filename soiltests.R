# Testing core methods data for correlations with digital soil map data

setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Working Tables")

library(vegan)
library(tidyverse)
library(cluster)
library(ggplot2)

soil.data.table <- read.csv("soil.data.table.csv")
names(soil.data.table)
soil.data.table <- select(soil.data.table, -X)
soil.data.table <- subset(soil.data.table, soil.data.table$PrimaryKey %in% analysis.table$PrimaryKey)
unique(soil.data.table$HorizonDepthLower)
h1 <- filter(soil.data.table, HorizonNumber == 1)
h2 <- filter(soil.data.table, HorizonNumber == 2)
h3 <- filter(soil.data.table, HorizonNumber == 3)
h4 <- filter(soil.data.table, HorizonNumber == 4)
min(h4$HorizonDepthLower)
max(h4$HorizonDepthLower)
# H1 lower depth ranges from 1 - 50
# H2 lower depth ranges from 5 - 90
# H3 lower depth ranges from 17 - 94
# H4 lower depth ranges from 25 - 93
plot(soil.data.table$HorizonDepthLower, soil.data.table$HorizonNumber)
names(h1)
h1 <- select(h1, PrimaryKey, H1UpperD = HorizonDepthUpper, H1LowerD = HorizonDepthLower, 
             H1Texture = Texture, H1Clay = PercentClay, H1ClayEst = ClayEst, H1Hue = ESD_Hue,
             H1Value = ESD_Value, H1Chroma = ESD_Chroma, H1ColorType = ESD_Color,
             H1Frags = TotalFragments, H1Eff = Effer)
h2 <- select(h2, PrimaryKey, H2UpperD = HorizonDepthUpper, H2LowerD = HorizonDepthLower, 
             H2Texture = Texture, H2Clay = PercentClay, H2ClayEst = ClayEst, H2Hue = ESD_Hue,
             H2Value = ESD_Value, H2Chroma = ESD_Chroma, H2ColorType = ESD_Color,
             H2Frags = TotalFragments, H2Eff = Effer)
h3 <- select(h3, PrimaryKey, H3UpperD = HorizonDepthUpper, H3LowerD = HorizonDepthLower, 
             H3Texture = Texture, H3Clay = PercentClay, H3ClayEst = ClayEst, H3Hue = ESD_Hue,
             H3Value = ESD_Value, H3Chroma = ESD_Chroma, H3ColorType = ESD_Color,
             H3Frags = TotalFragments, H3Eff = Effer)
h4 <- select(h4, PrimaryKey, H4UpperD = HorizonDepthUpper, H4LowerD = HorizonDepthLower, 
             H4Texture = Texture, H4Clay = PercentClay, H4ClayEst = ClayEst, H4Hue = ESD_Hue,
             H4Value = ESD_Value, H4Chroma = ESD_Chroma, H4ColorType = ESD_Color,
             H4Frags = TotalFragments, H4Eff = Effer)
soil.data.mon.wide <- left_join(h1, h2)
soil.data.mon.wide <- left_join(soil.data.mon.wide, h3)
soil.data.mon.wide <- left_join(soil.data.mon.wide, h4)
names(analysis.table)
temp <- select(analysis.table, PrimaryKey, Clay_0cm:OC_30cm, KSat_surf, KSat_5)
soil.data.mon.wide <- left_join(soil.data.mon.wide, temp)
names(soil.data.mon.wide)
soil.data.mon.wide.proxy <- soil.data.mon.wide %>%
  mutate(ProxySurf == ifelse())) %>%
  mutate()
