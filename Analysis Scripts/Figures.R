# Building figures with fuzzyclust_wholemon_gen

setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Tables")



# Add indicators to high.mems
# high.mems <- inner_join(high.mems, func.inds)

library(vegan)
library(tidyverse)
library(ggplot2)


# Play with colors 

# PCoA/Fuzzy Clusters
# Original gradient: colors <- c("darkseagreen4", "khaki3", "royalblue1", "darkseagreen1", 
            # "lightskyblue", "khaki3", "sienna3", "royalblue3", "snow4", "sienna4",
            #"khaki4", "darkseagreen3", "khaki1", "plum3", "royalblue4", "plum4")
# Edited colors
# Plot by groups
colors <- c("snow4", "darkseagreen4", "darkseagreen3", "darkseagreen1", "tan4", "tan3", 
            "orchid4","orchid3", "royalblue4", "royalblue3", "steelblue2", "lightskyblue1",
            "indianred4", "indianred3", "palevioletred1", "pink1")
# Updated colors, in order
colors <- c("darkseagreen4", "palevioletred1", "steelblue2", "darkseagreen1",  "lightskyblue1",
            "indianred3", "tan3", "royalblue3", "snow4", "tan4", "indianred4",
            "darkseagreen3", "pink1", "orchid3", "royalblue4", "orchid4")


#Edited cluster numbers to use for spiders
cluster.edit <- as.data.frame(veg.fanny$clustering)
names(cluster.edit)[names(cluster.edit) == "veg.fanny$clustering"] <- "OldCluster"
cluster.edit <- mutate(cluster.edit, NewClust = ifelse(OldCluster == 1, 1,
                                                       ifelse(OldCluster == 2, 10,
                                                              ifelse(OldCluster == 3, 15, 
                                                                     ifelse(OldCluster == 4, 3, 
                                                                            ifelse(OldCluster == 5, 16,
                                                                                   ifelse(OldCluster == 6, 9,
                                                                                          ifelse(OldCluster == 7, 7,
                                                                                                 ifelse(OldCluster == 8, 14,
                                                                                                        ifelse(OldCluster == 9, 12,
                                                                                                               ifelse(OldCluster == 10, 6,
                                                                                                                      ifelse(OldCluster == 11, 8, 
                                                                                                                             ifelse(OldCluster == 12, 2, 
                                                                                                                                    ifelse(OldCluster == 13, 11,
                                                                                                                                           ifelse(OldCluster == 14,5,
                                                                                                                                                  ifelse(OldCluster == 15, 13, 4))))))))))))))))








# Plot colors
plot(1:16, 1:16, col= colors, pch= 19, cex=3, xlab="", ylab="")
axis(1, seq(0,16,1))
# Ordinate
par(mar=c(5.1, 4.1, 4.1, 2.1))
par(xpd = T, mar = par()$mar + c(0,0,0,7))
ordiplot(vegPCA, cex.axis = 1.5, cex.lab = 1.5,
         cex.main = 1.5)
stars(veg.fanny$membership, locatio = vegPCA, draw.segm = TRUE, add = TRUE, scale = FALSE, len = 0.15, 
      col.segments = colors)


# Colors in order for new numbers
# ordispider(vegPCA, cluster.edit$NewClust, col = "gray", label = T, cex = 1)
par(mar=c(5, 4, 4, 2) + 0.1)
legend(0.48, 0.5, legend = c("1",
                               "2",
                               "3",
                               "4",
                               "5",
                               "6",
                               "7",
                               "8",
                               "9",
                               "10",
                               "11",
                               "12",
                               "13",
                               "14",
                               "15", 
                               "16"),
      col = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4", "plum3", "tan4", "tan3", "indianred4", "indianred3", 
              "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3", "steelblue2", "lightskyblue1"), 
      pt.bg = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4", "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3", "steelblue2", "lightskyblue1"), 
      bty = "n", pch = 21, cex = 1.4)
plantselect <- dplyr::select(fg.foliar, Pinus.edulis, Juniperus.monosperma, Juniperus.scopulorum,  Artemisia.tridentata, 
                             Rhizomatous.Elymus = Elymus.R, Bunch.Bouteloua = Bouteloua.B, Kraschenninikovia.lanata = Kraschenninikovia., Bare.soil = S, 
                             Large.gaps = Gap2, Artemisia.frigida, Cercocarpus, Gutierrezia, Bunch.Koeleria = Koeleria.B, 
                             Bunch.Muhlenbergia = Muhlenbergia.B, Opuntia, Symphoricarpos, Yucca)
fit <- envfit(vegPCA, plantselect, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
plot(fit, p.max = 0.05, col = "black", cex = 1.5)



high.mems <- mutate(high.mems, PH30div = PH_30cm/10)
# Add heights
high.mems <- inner_join(high.mems, mean.heights.wh.wide)
clusters <- dplyr::select(high.mems, PrimaryKey, Cluster)
mean.heights.wide <- inner_join(mean.heights.wide, clusters)
# Add TCI
high.mems <- inner_join(high.mems, tci)


# Reorder colors
colors <- c("darkseagreen4", "palevioletred1", "steelblue2", "darkseagreen1",  "lightskyblue1",
            "indianred3", "tan3", "royalblue3", "snow4", "tan4", "indianred4",
            "darkseagreen3", "pink1", "orchid3", "royalblue4", "orchid4")

# Elevation boxplot
ggplot(high.mems, aes(x = as.factor(Cluster), y = Elevation, fill = as.factor(Cluster)))+ 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(x = "Cluster Number", y = "Elevation (m)") +
  theme(plot.title = element_blank(), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        axis.title.y = element_text(face = "bold", size = 18),
        legend.position = "none") + 
  geom_point(alpha = 0.5)



# Precip 
ggplot(high.mems, aes(x = as.factor(Cluster), y = AvgPrecip, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Average Annual Precipitation (mm)") + 
  theme(axis.title.y = element_text(face = "bold", size = 18), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
        geom_point(alpha = 0.5) 

# Slope
high.mems.slope <- filter(high.mems, Slope < 70)
ggplot(high.mems.slope, aes(x = as.factor(Cluster), y = Slope, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Slope (%)") + 
  theme(axis.title.y = element_text(face = "bold", size = 18), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  geom_point(alpha = 0.5) 



# Depth
ggplot(high.mems, aes(x = as.factor(Cluster), y = Depth, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Soil Pit Depth (cm)") + 
  theme(axis.title.y = element_text(face = "bold", size = 18), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  geom_point(alpha = 0.5)  + scale_y_continuous(trans = "reverse")

# deptj (bottomplot)
ggplot(high.mems, aes(x = as.factor(Cluster), y = Depth, fill = as.factor(Cluster)))+ 
  geom_boxplot(color = "black", varwidth = TRUE) + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Soil Pit Depth (cm)", x = "Cluster Number") + 
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 28),  
        axis.title.y = element_text(face = "bold", size = 18), 
        axis.title.x = element_text(face = "bold", size = 18),
        axis.text.x = element_text(face = "bold", size = 14),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  geom_point(alpha = 0.5) + scale_y_continuous(trans = "reverse")


# PH right
ggplot(high.mems, aes(x = as.factor(Cluster), y = PH30div, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Soil pH at 30 cm") + 
  theme(axis.title.y = element_text(face = "bold", size = 18), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  scale_y_continuous(position = "right") +
  geom_point(alpha = 0.5) 









# SurfaceFrags(bottomplot)
ggplot(high.mems, aes(x = as.factor(Cluster), y = R, fill = as.factor(Cluster)))+ 
  geom_boxplot(color = "black", varwidth = TRUE) + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Coarse Fragments on Soil Surface (%)", x = "Cluster Number") + 
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 28),  
        axis.title.y = element_text(face = "bold", size = 18), 
        axis.title.x = element_text(face = "bold", size = 18),
        axis.text.x = element_text(face = "bold", size = 14),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  geom_point(alpha = 0.4) 


# OC (right)
ggplot(high.mems, aes(x = as.factor(Cluster), y = OC_5cm, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Soil Organic Carbon at 5 cm (g/kg)") + 
  theme(axis.title.y = element_text(face = "bold", size = 20), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  scale_y_continuous(position = "right") +
  geom_point(alpha = 0.5) 



# PH right
ggplot(high.mems, aes(x = as.factor(Cluster), y = PH30div, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Soil pH at 30 cm") + 
  theme(axis.title.y = element_text(face = "bold", size = 20), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  scale_y_continuous(position = "right") +
  geom_point(alpha = 0.5) 


# Surface Clay
ggplot(high.mems, aes(x = as.factor(Cluster), y = Clay_30cm, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Soil Clay (%) at 30 cm") + 
  theme(axis.title.y = element_text(face = "bold", size = 18), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  scale_y_continuous(position = "right") +
  geom_point(alpha = 0.5) 

# Sand
ggplot(high.mems, aes(x = as.factor(Cluster), y = Sand_0cm, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Soil Sand (%) at 0 cm") + 
  theme(axis.title.y = element_text(face = "bold", size = 18), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  scale_y_continuous(position = "right") +
  geom_point(alpha = 0.5) 


# rockd, bottom plot
ggplot(high.mems, aes(x = as.factor(Cluster), y = R, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Rock Fragments on Soil Surface (%)", x = "Cluster Number") + 
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 28),  
        axis.title.y = element_text(face = "bold", size = 16), 
        axis.title.x = element_text(face = "bold", size = 18),
        axis.text.x = element_text(face = "bold", size = 14),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  scale_y_continuous(position = "right") +
  geom_point(alpha = 0.4) 







# Slope, right
ggplot(high.mems, aes(x = as.factor(Cluster), y = Slope, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Slope (%)") + 
  theme(axis.title.y = element_text(face = "bold", size = 20), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  scale_y_continuous(position = "right") +
  geom_point(alpha = 0.5) 


# Sand, bottom plot
ggplot(high.mems, aes(x = as.factor(Cluster), y = Sand_0cm, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Sand (%) at Soil Surface", x = "Cluster Number") + 
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 28),  
        axis.title.y = element_text(face = "bold", size = 18), 
        axis.title.x = element_text(face = "bold", size = 18),
        axis.text.x = element_text(face = "bold", size = 14),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  scale_y_continuous(position = "right") +
  geom_point(alpha = 0.4) 




# Other indicators

# Heights
heightswh <- left_join(mean.heights.wh.wide, high.mems)
heightswh <- na.omit(heightswh)
heightswh <- distinct(heightswh)

ggplot(heightswh, aes(x = as.factor(Cluster), y =  herbaceous, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Mean herbaceous plant heights (cm)", x = "Cluster Number") + 
  theme(axis.title.y = element_text(face = "bold", size = 16), 
        axis.title.x = element_text(face = "bold", size = 12),
        axis.text.x = element_text(face = "bold", size = 12),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 12),
        legend.position = "none") + 
  geom_point(alpha = 0.5) 


ggplot(high.mems, aes(x = as.factor(Cluster), y = SS_T, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Soil stability, canopy cover", x = "Cluster Number") + 
  theme(axis.title.y = element_text(face = "bold", size = 16), 
        axis.title.x = element_text(face = "bold", size = 12),
        axis.text.x = element_text(face = "bold", size = 12),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 12),
        legend.position = "none") + 
  geom_point(alpha = 0.5) +
  scale_y_continuous(breaks=seq(0, 6, 1))








# TCI
ggplot(high.mems, aes(x = as.factor(Cluster), y = TL, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "TCI") + 
  theme(axis.title.y = element_text(face = "bold", size = 20), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  geom_point(alpha = 0.5) 


# Heights
mean.heights.wh.wide <- select(mean.heights.wh.wide, -X)
mean.heights.wh.wide <- left_join(high.mems, mean.heights.wh.wide)








# Depth (bottomplot with x axis labels)
ggplot(analysis.table.assigned, aes(x = Site, y = Depth, fill = as.factor(Site)))+ 
  geom_boxplot(color = "black", varwidth = TRUE) +
  labs(y = "Soil Pit Depth (cm)", x = "Cluster Number") + 
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 28),  
        axis.title.y = element_text(face = "bold", size = 20), 
        axis.title.x = element_text(face = "bold", size = 24),
        axis.text.x = element_text(face = "bold", size = 14),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  geom_point(alpha = 0.4) 
  



# Plot heights within groups
sagebrush <- filter(mean.heights.wide, Cluster == 1 | Cluster == 2 | Cluster == 3)

# Heights
ggplot(sagebrush, aes(x = as.factor(Cluster), y =  Artemisia.tridentata, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1")) +
  labs(y = "Mean Herbaceous Heights (cm)") + 
  theme(axis.title.y = element_text(face = "bold", size = 20), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  geom_point(alpha = 0.5) 


westernwheat <- filter(high.mems, Cluster == 8 | Cluster == 9 | Cluster == 10 | Cluster == 11)
ggplot(westernwheat, aes(x = as.factor(Cluster), y =  herbaceous, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("indianred4", "indianred3", 
                               "palevioletred1", "pink1")) +
  labs(y = "Mean Herbaceous Heights (cm)") + 
  theme(axis.title.y = element_text(face = "bold", size = 20), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  geom_point(alpha = 0.5) 

winterfat <- filter(high.mems, Cluster == 4 | Cluster == 5)
ggplot(winterfat, aes(x = as.factor(Cluster), y = herbaceous, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("indianred4", "indianred3", 
                               "palevioletred1", "pink1")) +
  labs(y = "Mean Herbaceous Heights (cm)") + 
  theme(axis.title.y = element_text(face = "bold", size = 20), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  geom_point(alpha = 0.5) 

bogr <- filter(high.mems, Cluster == 13 | Cluster == 14 | Cluster == 15 | Cluster == 16)
ggplot(bogr, aes(x = as.factor(Cluster), y = herbaceous, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Mean Herbaceous Heights (cm)") + 
  theme(axis.title.y = element_text(face = "bold", size = 20), 
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  geom_point(alpha = 0.5) 


# Species across all clustesr
ggplot(high.mems, aes(x = as.factor(Cluster), y = Symphoricarpos, fill = as.factor(Cluster)))+ 
  geom_boxplot(color = "black", varwidth = TRUE) + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) +
  labs(y = "Foliar Cover (%)", x = "Cluster Number") + 
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 28),  
        axis.title.y = element_text(face = "bold", size = 20), 
        axis.title.x = element_text(face = "bold", size = 24),
        axis.text.x = element_text(face = "bold", size = 14),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none") + 
  geom_point(alpha = 0.4) 


# Highlight some groups in boxplot (for ESD pres)
high.mems <- mutate(high.mems, Type = ifelse(Cluster == 1, "Highlight1",
                                             ifelse(Cluster == 2, "Highlight2",
                                                    ifelse(Cluster == 3, "Highlight3", "None"))))


# Bottom
ggplot(high.mems, aes(x = as.factor(Cluster), y = AvgPrecip, fill = Type))+ 
  geom_boxplot() + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "gray")) +
  labs(y = "Average annual precipitation (mm)", x = "Cluster Number") +
  theme(plot.title = element_blank(),  axis.title.y = element_text(face = "bold", size = 16), 
        legend.position = "none", axis.text.y = element_text(face = "bold", size = 16), 
        axis.title.x = element_text(face = "bold", size = 16),
        axis.text.x = element_text(face = "bold", size = 16)) + 
  geom_point(alpha = 0.5) 

# Top
  ggplot(high.mems, aes(x = as.factor(Cluster), y = AvgPrecip, fill = Type))+ 
  geom_boxplot() + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "gray", "gray")) +
  labs(y = "Average Annual Precipitation (mm)") +
  theme(plot.title = element_blank(), 
        legend.position = "none", 
        axis.text.y = element_text(face = "bold", size = 16),
        axis.title.y = element_text(face = "bold", size = 16),
        axis.title.x = element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank()) + 
    geom_point(alpha = 0.5) 
  
names(high.mems)

  



# Play
colors <- c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4", "plum3", "sienna4", "sienna3", "khaki4", "khaki3", "khaki2",
            "khaki1", "snow4", "royalblue4", "royalblue3", "royalblue1",  "lightskyblue")
# Plot
ggplot(high.mems, aes(x = as.factor(ClusterNum), y = Longitude, color = as.factor(ClusterNum)))+ 
  geom_boxplot(color = "black",
               fill = as.factor(colors)) + labs(x = "Cluster Number") +
  theme(plot.title = element_text(hjust = 0.5))




# Treatstack
treated <- filter(high.mems, TreatCat != "N")
table(treated$Cluster)
treated <- mutate(treated, TreatName = ifelse(TreatCat == "C", "Chemical",
                                              ifelse(TreatCat == "F", "Fire",
                                                     ifelse(TreatCat == "M" | TreatCat == "MS", "Mechanical", "NA"))))
treated <- mutate(treated, ClustName = ifelse(Cluster == 3, "3: Big sagebrush/bare soil",
                                              ifelse(Cluster == 6, "6: Closed forest",
                                                     ifelse(Cluster == 7, "7: Open forest",
                                                            ifelse(Cluster == 8, "8: Western wheat/C4 bunchgrass/big sagebrush",
                                                                   ifelse(Cluster == 9, "9: Western wheat/big sagebrush",
                                                                          ifelse(Cluster == 10, "10: Western wheat/bare soil",
                                                                                 ifelse(Cluster == 11, "11: Invaded grassland",
                                                                                        ifelse(Cluster == 13, "13: Perennial bunchgrass",
                                                                                               ifelse(Cluster == 14, "14: Perennial bunchgrass/subshrub",
                                                                                                      ifelse(Cluster == 15, "15: Invaded bunchgrass", "16: Grass/shrub/subshrub/large gaps")))))))))))
treated <- mutate(treated, ClustBroad = ifelse(ClusterNum == 1.3, "Big Sagebrush",
                                         ifelse(ClusterNum == 3.1 | ClusterNum == 3.2, "Forest",
                                                ifelse(ClusterNum == 4.1 | ClusterNum == 4.2 | ClusterNum == 4.3 | ClusterNum == 4.4, "Western Wheat", "Blue Grama/Snakeweed"))))



ggplot(treated, aes(fill = ClustName, x = TreatName, y = Cluster)) + geom_bar(position = "fill", stat = "identity") +
  scale_fill_manual(values = c("palevioletred1", "pink1", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1", "darkseagreen1", 
                               "tan4", "tan3", "indianred4", "indianred3"))  +
  labs(title = "Vegetation clusters within treatments", x = "Treatment Type", y = "Proportion of Treatment", 
       fill = "Vegetation Cluster") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16),  
        axis.title.x = element_text(face = "bold"), axis.title.y = element_text(face = "bold"),
        legend.title = element_text(size = 14, face = "bold"), legend.text = element_text(size = 12))







# Treatstack for all 
treated <- filter(analysis.table.assigned, TreatCat != "N")
table(treated$Cluster)
treated <- mutate(treated, TreatName = ifelse(TreatCat == "C", "Chemical",
                                              ifelse(TreatCat == "F", "Fire",
                                                     ifelse(TreatCat == "M" | TreatCat == "MS", "Mechanical", "NA"))))
treated <- mutate(treated, ClustName = ifelse(Cluster == 3, "3: Big sagebrush/bare soil",
                                              ifelse(Cluster == 6, "6: Closed forest",
                                                     ifelse(Cluster == 7, "7: Open forest",
                                                            ifelse(Cluster == 8, "8: Western wheat/C4 bunchgrass/big sagebrush",
                                                                   ifelse(Cluster == 9, "9: Western wheat/big sagebrush",
                                                                          ifelse(Cluster == 10, "10: Western wheat/bare soil",
                                                                                 ifelse(Cluster == 11, "11: Invaded grassland",
                                                                                        ifelse(Cluster == 13, "13: Perennial bunchgrass",
                                                                                               ifelse(Cluster == 14, "14: Perennial bunchgrass/subshrub",
                                                                                                      ifelse(Cluster == 15, "15: Invaded bunchgrass", 
                                                                                                             ifelse(Cluster == 16, "16: Grass/shrub/subshrub/large gaps", "21: Perennial grass/shrub/post-fire"))))))))))))
treated <- mutate(treated, ClustBroad = ifelse(ClusterNum == 1.3, "Big Sagebrush",
                                               ifelse(ClusterNum == 3.1 | ClusterNum == 3.2, "Forest",
                                                      ifelse(ClusterNum == 4.1 | ClusterNum == 4.2 | ClusterNum == 4.3 | ClusterNum == 4.4, "Western Wheat", "Blue Grama/Snakeweed"))))




ggplot(treated, aes(fill = as.factor(ClustName), x = TreatName, y = as.factor(Cluster))) + geom_bar(position = "fill", stat = "identity") +
  scale_fill_manual(values = c("palevioletred1", "pink1", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1", "darkseagreen1", 
                               "tan4", "tan3", "indianred4", "indianred3", "darkgoldenrod1"))  +
  labs(title = "Vegetation clusters within treatments", x = "Treatment Type", y = "Proportion of Treatment", 
       fill = "Vegetation Cluster") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16),  
        axis.title.x = element_text(face = "bold"), axis.title.y = element_text(face = "bold"),
        legend.title = element_text(size = 10, face = "bold"), legend.text = element_text(size = 10)) 
