# RidgePlots

setwd("C:\\Users\\aheller\\Desktop\\ESDs\\Analysis\\esd-dev\\Working Tables")
setwd("C:\\Users\\ahell\\Desktop\\RGdNNM\\Analysis\\esd-dev\\Working Tables")


library(vegan)
library(tidyverse)
library(ggplot2)

colors <- c("darkseagreen4", "palevioletred1", "steelblue2", "darkseagreen1",  "lightskyblue1",
            "indianred3", "tan3", "royalblue3", "snow4", "tan4", "indianred4",
            "darkseagreen3", "pink1", "orchid3", "royalblue4", "orchid4")
# Plot colors
plot(1:16, 1:16, col= colors, pch= 19, cex=3, xlab="", ylab="")
axis(1, seq(0,16,1))


ordiplot(vegPCA, main = "Fuzzy Clusters - Plant Abundance")
stars(veg.fanny$membership, locatio = vegPCA, draw.segm = TRUE, add = TRUE, scale = FALSE, len = 0.12, 
      col.segments = colors)
ordispider(vegPCA, veg.fanny$clustering, col = "gray", label = T)
legend("topright", legend = paste("Cluster", 1:16),
       col = colors, pt.bg = colors, bty = "n", pch = 21, cex = .70)


library(ggridges)
high.mems <- mutate(high.mems, ClusterNum = ifelse(Cluster == "V1", 1,
                                                   ifelse(Cluster == "V2", 10,
                                                          ifelse(Cluster == "V3", 15,
                                                                 ifelse(Cluster == "V4", 3,
                                                                        ifelse(Cluster == "V5", 16,
                                                                               ifelse(Cluster == "V6", 9,
                                                                                      ifelse(Cluster == "V7", 7,
                                                                                             ifelse(Cluster == "V8", 14,
                                                                                                    ifelse(Cluster == "V9", 12,
                                                                                                           ifelse(Cluster == "V10", 6, 
                                                                                                                  ifelse(Cluster == "V11", 8,
                                                                                                                         ifelse(Cluster == "V12", 2,
                                                                                                                                ifelse(Cluster == "V13", 11,
                                                                                                                                       ifelse(Cluster == "V14", 5,
                                                                                                                                              ifelse(Cluster == "V15", 13, 4))))))))))))))))
high.mems <- mutate(high.mems, ClusterName = ifelse(ClusterNum == 1, "1: Big sagebrush/perennial grass",
                                                    ifelse(ClusterNum == 2, "2: Big sagebrush/trees",
                                                           ifelse(ClusterNum == 3, "3: Big sagebrush/gaps",
                                                                  ifelse(ClusterNum == 4, "4: Winterfat/perennial grass",
                                                                         ifelse(ClusterNum == 5, "5: Winterfat",
                                                                                ifelse(ClusterNum == 6, "6: Pinon/Pinon-juniper Forest",
                                                                                       ifelse(ClusterNum == 7, "7: Mixed forest",
                                                                                              ifelse(ClusterNum == 8, "8: Western wheatgrass",
                                                                                                     ifelse(ClusterNum == 9, "9: Western wheatgrass/big sagebrush",
                                                                                                            ifelse(ClusterNum == 10, "10: Western wheatgrass/bare soil",
                                                                                                                   ifelse(ClusterNum == 11, "11: Western wheatgrass/large gaps",
                                                                                                                          ifelse(ClusterNum == 12, "12: Black sagebrush",
                                                                                                                                 ifelse(ClusterNum == 13, "13: Blue grama",
                                                                                                                                        ifelse(ClusterNum == 14, "14: Blue grama/snakeweed",
                                                                                                                                               ifelse(ClusterNum == 15, "15: Blue grama/snakeweed/large gaps", "16: Snakeweed/bare soil"))))))))))))))))
# Elevation
ggplot(high.mems, aes(y = reorder(as.factor(ClusterNum), desc(ClusterNum)), x = Elevation, fill = as.factor(ClusterNum))) +
  geom_density_ridges(alpha = 0.8, scale = 1.5, bins = 10) + 
  scale_fill_manual(name = "Vegetation Clusters",
                    labels = c("1: Big sagebrush/perennial grass",
                               "2: Big sagebrush/trees",
                               "3: Big sagebrush/gaps",
                               "4: Winterfat/perennial grass",
                               "5: Winterfat",
                               "6: Pinon/Pinon-juniper Forest",
                               "7: Mixed forest",
                               "8: Western wheatgrass",
                               "9: Western wheatgrass/big sagebrush",
                               "10: Western wheatgrass/bare soil",
                               "11: Western wheatgrass/large gaps",
                               "12: Black sagebrush",
                               "13: Blue grama",
                               "14: Blue grama/snakeweed",
                               "15: Blue grama/snakeweed/large gaps", 
                               "16: Snakeweed/bare soil"),
                    values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) + 
  labs(title = "Elevation Across Clusters", 
     x = "Elevation (m)", y = "Cluster Number") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 20), 
        axis.title.x = element_text(face = "bold", size = 16),
        axis.text.x = element_text(face = "bold", size = 14),
        axis.title.y = element_text(face = "bold", size = 16),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.title = element_text(face = "bold", size = 14),
        legend.text = element_text(size = 10))



# Precip, left
ggplot(high.mems, aes(y = reorder(as.factor(ClusterNum), desc(ClusterNum)), x = AvgPrecip, fill = as.factor(ClusterNum))) +
  geom_density_ridges(alpha = 0.8) + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) + 
  labs(title = "Precipitation Across Clusters", 
       x = "Average Annual Precipitation (mm)", y = "Cluster Number") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 20),  axis.title.y = element_text(face = "bold", size = 16), 
        axis.title.x = element_text(face = "bold", size = 16),
        axis.text.x = element_text(face = "bold", size = 14),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none")

# Depth, left
ggplot(high.mems, aes(y = reorder(as.factor(ClusterNum), desc(ClusterNum)), x = Depth, fill = as.factor(ClusterNum))) +
  geom_density_ridges(alpha = 0.8) + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) + 
  labs(title = "Soil Pit Depth Across Clusters", 
       x = "Soil Pit Depth (cm)", y = "Cluster Number") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 20),  axis.title.y = element_text(face = "bold", size = 16), 
        axis.title.x = element_text(face = "bold", size = 16),
        axis.text.x = element_text(face = "bold", size = 14),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none")



# Frags, left
ggplot(high.mems, aes(y = reorder(as.factor(ClusterNum), desc(ClusterNum)), x = SurfaceFrags, fill = as.factor(ClusterNum))) +
  geom_density_ridges(alpha = 0.8) + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) + 
  labs(title = "Surface Fragments Across Clusters", 
       x = "Percent Surface Fragments", y = "Cluster Number") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 20),  axis.title.y = element_text(face = "bold", size = 16), 
        axis.title.x = element_text(face = "bold", size = 16),
        axis.text.x = element_text(face = "bold", size = 14),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none")









# Horizontal 
# Elevation
ggplot(high.mems, aes(y = reorder(as.factor(ClusterNum), desc(ClusterNum)), x = Elevation, fill = as.factor(ClusterNum))) +
  geom_density_ridges(alpha = 0.8, rel_min_height = 0.01) + 
  scale_fill_manual(name = "Vegetation Clusters",
                    labels = c("1: Big sagebrush/perennial grass",
                               "2: Big sagebrush/trees",
                               "3: Big sagebrush/gaps",
                               "4: Winterfat/perennial grass",
                               "5: Winterfat",
                               "6: Pinon/Pinon-juniper Forest",
                               "7: Mixed forest",
                               "8: Western wheatgrass",
                               "9: Western wheatgrass/big sagebrush",
                               "10: Western wheatgrass/bare soil",
                               "11: Western wheatgrass/large gaps",
                               "12: Black sagebrush",
                               "13: Blue grama",
                               "14: Blue grama/snakeweed",
                               "15: Blue grama/snakeweed/large gaps", 
                               "16: Snakeweed/bare soil"),
                    values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) + 
  labs(title = "Elevation Across Clusters", 
       x = "Elevation (m)", y = "Cluster Number") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 20), 
        axis.title.x = element_text(face = "bold", size = 16),
        axis.text.x = element_text(face = "bold", size = 14),
        axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        legend.title = element_text(face = "bold", size = 14),
        legend.text = element_text(size = 10))



# Precip, left
ggplot(high.mems, aes(y = reorder(as.factor(ClusterNum), desc(ClusterNum)), x = AvgPrecip, fill = as.factor(ClusterNum))) +
  geom_density_ridges(alpha = 0.8, rel_min_height = 0.01) + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) + 
  labs(title = "Precipitation Across Clusters", 
       x = "Average Annual Precipitation (mm)", y = "Cluster Number") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 20), 
        axis.title.x = element_text(face = "bold", size = 16),
        axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        legend.position = "none")





# MaxEff left
ggplot(high.mems, aes(y = reorder(as.factor(Cluster), desc(Cluster)), x = MaxEff, fill = as.factor(Cluster))) +
  geom_density_ridges(alpha = 0.8, rel_min_height = 0.01) + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) + 
  labs(title = "Precipitation Across Clusters", 
       x = "Average Annual Precipitation (mm)", y = "Cluster Number") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 20), 
        axis.title.x = element_text(face = "bold", size = 16),
        axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        legend.position = "none")


# Depth, left
ggplot(high.mems, aes(y = reorder(as.factor(ClusterNum), desc(ClusterNum)), x = Depth, fill = as.factor(ClusterNum))) +
  geom_density_ridges(alpha = 0.8, rel_min_height = 0.01) + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) + 
  labs(title = "Soil Pit Depth Across Clusters", 
       x = "Soil Pit Depth (cm)", y = "Cluster Number") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 20),  axis.title.y = element_text(face = "bold", size = 16), 
        axis.title.x = element_text(face = "bold", size = 16),
        axis.text.x = element_text(face = "bold", size = 14),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none")



# Depth, left
ggplot(high.mems, aes(y = reorder(as.factor(ClusterNum), desc(ClusterNum)), x = Depth, fill = as.factor(ClusterNum))) +
  geom_density_ridges(alpha = 0.8) + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) + 
  labs(title = "Soil Pit Depth Across Clusters", 
       x = "Soil Pit Depth (cm)", y = "Cluster Number") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 20),  axis.title.y = element_text(face = "bold", size = 16), 
        axis.title.x = element_text(face = "bold", size = 16),
        axis.text.x = element_text(face = "bold", size = 14),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none")




# With histogram instead
# Depth
ggplot(high.mems, aes(y = reorder(as.factor(ClusterNum), desc(ClusterNum)), x = Depth, fill = as.factor(ClusterNum))) +
  geom_density_ridges(alpha = 0.8, stat = "binline", bins = 10) + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) + 
  labs(title = "Soil Pit Depth Across Clusters", 
       x = "Soil Pit Depth (cm)", y = "Cluster Number") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 20),  axis.title.y = element_text(face = "bold", size = 16), 
        axis.title.x = element_text(face = "bold", size = 16),
        axis.text.x = element_text(face = "bold", size = 14),
        axis.text.y = element_text(face = "bold", size = 14),
        legend.position = "none")

# Precip
ggplot(high.mems, aes(y = reorder(as.factor(ClusterNum), desc(ClusterNum)), x = AvgPrecip, fill = as.factor(ClusterNum))) +
  geom_density_ridges(alpha = 0.8, stat = "binline") + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) + 
  labs(title = "Precipitation Across Clusters", 
       x = "Average Annual Precipitation (mm)", y = "Cluster Number") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 20), 
        axis.title.x = element_text(face = "bold", size = 16),
        axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        legend.position = "none")


# OC
ggplot(high.mems, aes(y = as.factor(Cluster), x = OC_5cm, fill = as.factor(Cluster))) +
  geom_density_ridges(alpha = 0.8, stat = "binline") + 
  scale_fill_manual(values = c("darkseagreen4", "darkseagreen3", "darkseagreen1", "plum4",
                               "plum3", "tan4", "tan3", "indianred4", "indianred3", 
                               "palevioletred1", "pink1", "snow4", "royalblue4", "royalblue3",
                               "steelblue2", "lightskyblue1")) + 
  labs( x = "Organic Carbon at 5 cm (g/kg)", y = "Cluster Number") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 20), 
        axis.title.x = element_text(face = "bold", size = 16),
        axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        legend.position = "none")
