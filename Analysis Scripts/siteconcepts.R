setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")


library(tidyverse)
library(vegan)
library(cluster)

high.mems.2 <- mutate(high.mems, TreatCat2 = ifelse(TreatCat == "M" | TreatCat == "MS", "M", high.mems$TreatCat))
# Split by concepts
c1 <- filter(high.mems, PH_30cm < 73)
table(c1$Cluster)
c1sum <- c1 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())
min(c1$Elevation)
max(c1$Elevation)
min(c1$AvgPrecip)


c2 <- filter(high.mems, PH_30cm == 73 & Depth < 60 | PH_30cm == 74 & Depth < 60)
table(c2$Cluster)
c2sum <- c2 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())

c3 <- filter(high.mems, PH_30cm == 73 & Depth > 59 | PH_30cm == 74 & Depth > 59)
table(c3$Cluster)
c3sum <- c3 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())

c4 <- filter(high.mems, Elevation < 2267 & PH_30cm > 74)
table(c4$Cluster)
c4sum <- c4 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())

c5 <- filter(high.mems, Elevation > 2266 & Elevation < 2338 & Slope < 4.5 & PH_30cm > 82) 
table(c5$Cluster)
c5sum <- c5 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())

c6 <- filter(high.mems, Elevation > 2266 & Elevation < 2338 & Slope < 4.5 & PH_30cm > 74 & PH_30cm < 83)
table(c6$Cluster)
c6sum <- c6 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())

c7 <- filter(high.mems, Elevation > 2266 & Elevation < 2338 & Slope > 4.4 & PH_30cm > 74 & PH_30cm < 83 & Depth < 70)
table(c7$Cluster)
c7sum <- c7 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())



c8 <- filter(high.mems, Elevation > 2266 & Elevation < 2338 & Slope > 4.4 & PH_30cm > 74 & PH_30cm < 83 & Depth > 69)
table(c8$Cluster)
c8sum <- c8 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())


c9 <- filter(high.mems, Elevation > 2337  & PH_30cm > 80 & Depth < 70)
table(c9$Cluster)
c9sum <- c9 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())



c10 <- filter(high.mems, Elevation > 2337  & PH_30cm > 80 & Depth > 69)
c10sum <- c10 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())




c11 <- filter(high.mems, Elevation > 2337 & Elevation < 2520  & PH_30cm > 74 & PH_30cm < 81 & Slope < 2.2)
c11sum <- c11 %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())

c12sum <- high.mems %>%
  filter(Elevation > 2337 & Elevation < 2520  & PH_30cm > 74 & PH_30cm < 81 & Slope > 2.2) %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())


c13sum <- high.mems %>%
  filter(Elevation > 2337 & Elevation < 2520  & PH_30cm > 80) %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())



c14sum <- high.mems %>%
  filter(Elevation > 2519  & PH_30cm > 75) %>%
  group_by(TreatCat, Cluster) %>%
  summarize(Count = n())

min(c2$Elevation)
min(c3$Elevation)




high.mems.assign <- high.mems %>%
  mutate(Site = ifelse(PH_30cm < 73, 1,
                       ifelse(PH_30cm > 72 & PH_30cm < 75 & Depth < 60, 2,
                              ifelse(PH_30cm > 72 & PH_30cm < 75 & Depth > 59, 3,
                                     ifelse(Elevation < 2267 & PH_30cm > 74, 4,
                                            ifelse(Elevation > 2266 & Elevation < 2338 & Slope < 4.5 & PH_30cm > 82, 5,
                                                   ifelse(Elevation > 2266 & Elevation < 2338 & Slope < 4.5 & PH_30cm > 74 & PH_30cm < 83, 6,
                      ifelse(Elevation > 2266 & Elevation < 2338 & Slope > 4.4 & Depth < 70, 7,
                             ifelse(Elevation > 2266 & Elevation < 2338 & Slope > 4.4 & Depth > 69, 8,
                                ifelse(Elevation > 2337 & PH_30cm > 80 & Depth < 70, 9,
                                    ifelse(Elevation > 2337 & PH_30cm > 80 & Depth > 69, 10,
                                           ifelse(Elevation > 2337 & Elevation < 2521 & PH_30cm > 74 & PH_30cm < 81 & Slope < 2.2, 11,
                                                  ifelse(Elevation > 2337 & Elevation < 2521 & PH_30cm > 74 & PH_30cm < 81 & Slope > 2.2, 12,
                                                         ifelse(Elevation > 2337 & Elevation < 2521 & PH_30cm > 80, 13,
                                                                ifelse(Elevation > 2519 & PH_30cm > 74 & PH_30cm < 81, 14, "N")))))))))))))))
temp <- select(topmems, PlotID, MLRA)

names(high.mems.assign)

high.mems.assigned$V <- "V"
high.mems.assigned <- select(high.mems.assigned, PrimaryKey, V, Site, Cluster)
high.mems.assigned <- unite(high.mems.assigned, Final, V:Cluster, sep = ".")

high.mems.sep <- select(high.mems.assign, PrimaryKey, PlotID, Site, Cluster, TreatCat)

# Low mems
lowmems.assign.simple <- read.csv("lowmems.assign.simple.csv")
low.sites <- low.mems %>%
  mutate(Site = ifelse(PH_30cm < 73, 1,
                       ifelse(PH_30cm > 72 & PH_30cm < 75 & Depth < 60, 2,
                              ifelse(PH_30cm > 72 & PH_30cm < 75 & Depth > 59, 3,
                                     ifelse(Elevation < 2267 & PH_30cm > 74, 4,
                                            ifelse(Elevation > 2266 & Elevation < 2338 & Slope < 4.5 & PH_30cm > 82, 5,
                                                   ifelse(Elevation > 2266 & Elevation < 2338 & Slope < 4.5 & PH_30cm > 74 & PH_30cm < 83, 6,
                                                          ifelse(Elevation > 2266 & Elevation < 2338 & Slope > 4.4 & Depth < 70, 7,
                                                                 ifelse(Elevation > 2266 & Elevation < 2338 & Slope > 4.4 & Depth > 69, 8,
                                                                        ifelse(Elevation > 2337 & PH_30cm > 80 & Depth < 70, 9,
                                                                               ifelse(Elevation > 2337 & PH_30cm > 80 & Depth > 69, 10,
                                                                                      ifelse(Elevation > 2337 & Elevation < 2521 & PH_30cm > 74 & PH_30cm < 81 & Slope < 2.2, 11,
                                                                                             ifelse(Elevation > 2337 & Elevation < 2521 & PH_30cm > 74 & PH_30cm < 81 & Slope > 2.2, 12,
                                                                                                    ifelse(Elevation > 2337 & Elevation < 2521 & PH_30cm > 80, 13,
                                                                                                           ifelse(Elevation > 2519 & PH_30cm > 74 & PH_30cm < 81, 14, "N")))))))))))))))
names(lowmems.assign.simple) 
names(low.sites)
low.sites <- select(low.sites, PrimaryKey, PlotID, TreatCat, Site)

low.sites <- left_join(low.sites, lowmems.assign.simple)

low.sites <- unite(low.sites, Final, V, Site, Cluster, sep = ".")
low.sites <- select(low.sites, PrimaryKey, Final)

all.assigned.sep <- rbind(high.mems.sep, low.sites)

sep.summary <- all.assigned.sep %>%
  group_by(Site, Cluster) %>%
  summarise(Count = n())
write.csv(sep.summary, "sep.summary.csv")

sep.summary.t <- all.assigned.sep %>%
  group_by(Site, Cluster, TreatCat) %>%
  summarise(Count = n())
write.csv(sep.summary.t, "sep.summary.t.csv")

mlras <- select(analysis.table, PrimaryKey, MLRA)

sep.sum.mlra <- all.assigned.sep %>%
  left_join(mlras) %>%
  mutate(TreatCatB = ifelse(TreatCat == "M" | TreatCat == "MS", "M",
                            ifelse(TreatCat == "F", "F",
                                   ifelse(TreatCat == "C", "C", "N")))) %>%
  group_by(Site, MLRA, Cluster, TreatCatB) %>%
  summarise(Count = n())
write.csv(sep.sum.mlra, "sep.sum.mlra.csv")

all.assigned <- rbind(high.mems.assigned, lowmems.assign)


concept.sum <- all.assigned %>%
  group_by(Final) %>%
  summarize(Count = n())


plotIDs <- select(topmems, PrimaryKey, PlotID, TreatCat, TreatType, TimeSince)

all.assigned <- left_join(all.assigned, plotIDs)




write.csv(all.assigned, "all.assigned.csv")



# Summaries cover by plot concepts

analysis.table.assigned <- left_join(all.assigned.sep, analysis.table)


assigned.means <- analysis.table.assigned %>%
  dplyr::select(Abies:Yucca, S, Gap2, Site, Cluster, TreatCat) %>%
  gather(Species, MeanCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Site, Cluster, TreatCat, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(mean))

assigned.min <- analysis.table.assigned  %>%
  dplyr::select(Abies:Yucca, S, Gap2, Site, Cluster, TreatCat) %>%
  gather(Species, MinCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Site, Cluster, TreatCat, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(min))

assigned.max <- analysis.table.assigned %>%
  dplyr::select(Abies:Yucca, S, Gap2,  Site, Cluster, TreatCat) %>%
  gather(Species, MaxCover, Abies:Gap2, factor_key = FALSE) %>%
  group_by(Site, Cluster, TreatCat, Species) %>%
  select_if(is.numeric) %>%
  summarise_all(funs(max))

assigned.sums <- assigned.means %>%
  inner_join(assigned.min) %>%
  inner_join(assigned.max) %>%
  filter(MeanCover > 0 | MinCover > 0 | MaxCover > 0)
write.csv(assigned.sums, "assigned.sums.csv")



assigned.sprich <- select(topmems.sprich, -Cluster)
assigned.sprich <- subset(assigned.sprich, assigned.sprich$PrimaryKey %in% all.assigned.T$PrimaryKey)
assigned.sprich <- left_join(assigned.sprich, all.assigned.T)

assigned.sprich <- assigned.sprich %>%
  select(FinalT, Abies:Yucca) %>%
  gather(Species, Count, Abies:Yucca) %>%
  filter(Count > 0)
  
write.csv(assigned.sprich, "assigned.sprich.csv")




# Indcator species analysis 
# Try indicator species analysis with presence/absence species richness
library(labdsv)
sprich.wide.subset <- subset(sprich.wide, sprich.wide$PrimaryKey %in% all.assigned.T$PrimaryKey)
spgroups <- all.assigned.T$FinalT
spgroups
sprich.pa <- select(sprich.wide.subset, -PrimaryKey)
# Remote species with no presence
colSums(sprich.pa)
sprich.pa <- select(sprich.pa, -Almutaster, -Artemisia.bigelovii, 
                    -Brickellia, -Bromus.b, -Chaenactis, -Cholla, -Cryptantha, -Dalea, -Ephedra, 
                    -Escobaria, -Fallugia, -Helianthella, -Heliomeris, -Iris, -Lactuca, -Lesquerella,
                    -Mertensia, -Pediocactus, -Platyschkuhria, -Sarcobatus, 
                    -Stephanomeria, -Tradescantia)
indval <- indval(sprich.pa, all.assigned.T$FinalT)
summary(indval)
gr <- indval$maxcls[indval$pval<=0.05]
iv <- indval$indcls[indval$pval<=0.05]
pv <- indval$pval[indval$pval<=0.05]
fr <- apply(fg.foliar>0, 2, sum)[indval$pval<=0.05]
indvalsummary <- data.frame(group=gr, indval=iv, pvalue=pv, freq=fr)
indvalsummary <- indvalsummary[order(indvalsummary$group, -indvalsummary$indval),]
indvalsummary
# Other package
library(indicspecies)
spgroups
indval <- multipatt(sprich.pa, spgroups, control = how(nperm=999))
summary(indval)




# Individual site summaries
site4 <- filter(analysis.table.assigned, Site == 4)
site4sprich <- sprich.wide %>%
  subset(sprich.wide$PrimaryKey %in% site4$PrimaryKey) %>%
  gather(Species, Count, Abies:Yucca) %>%
  filter(Count > 0)

site4 <- select(site4, PrimaryKey, PlotID, Cluster, TreatCat)

site4sprich <- inner_join(site4sprich, site4)
site4sprichsum <- site4sprich %>%
  group_by(TreatCat, Cluster, Species) %>%
  summarise(CountSum = n())
write.csv(site4sprichsum, "site4sprichsum.csv")




site5 <- filter(analysis.table.assigned, Site == 5)
site5sprich <- sprich.wide %>%
  subset(sprich.wide$PrimaryKey %in% site5$PrimaryKey) %>%
  gather(Species, Count, Abies:Yucca) %>%
  filter(Count > 0)

site5 <- select(site5, PrimaryKey, PlotID, Cluster, TreatCat)
site5sprich <- inner_join(site5sprich, site5)
site5sprichsum <- site5sprich %>%
  group_by(TreatCat, Cluster, Species) %>%
  summarise(CountSum = n())
write.csv(site5sprichsum, "site5sprichsum.csv")


site7 <- filter(analysis.table.assigned, Site == 7)
site7 <- select(site7, PrimaryKey, PlotID, Cluster, TreatCat)




site1 <- filter(analysis.table.assigned, Site == 1)


write.csv(analysis.table.assigned, "analysis.table.assigned.csv")





# Soil summaries across sites
# join new soil vars with analysis.table.assigned
analysis.table.assigned <- left_join(analysis.table.assigned, soil.data.newvars)

# Boxplots of AIM standard depths across sites
ggplot(analysis.table.assigned, aes(x = as.factor(Site), y = AvgPrecip, fill = as.factor(Site))) + 
  geom_boxplot(color = "black", varwidth = TRUE) 

ggplot(analysis.table.assigned, aes(x = as.factor(Site), y = Clay15, fill = as.factor(Site))) + 
  geom_boxplot(color = "black", varwidth = TRUE) 

temp <- filter(analysis.table.assigned, Site == 1 | Site == 2)

ggplot(temp, aes(x = as.factor(Site), y = Clay30, fill = as.factor(Site))) + 
  geom_boxplot(color = "black", varwidth = TRUE) 
