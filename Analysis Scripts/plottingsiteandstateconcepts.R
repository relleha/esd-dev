###### LOOKING MORE CLOSELY AT TREATED PLOTS
# Filter treated plots
treated <- filter(topmems, TreatCat != "N")
# 79 treated plots
treated.high <- filter(high.mems, TreatCat != "N")
# 53 of the treated plots have high membership values (26 do not; 33%)
# How many treated plots in each cluster?
table(high.mems$Cluster)
table(treated.high$Cluster)
# Treatment plot
treated <- mutate(treated, TreatName = ifelse(TreatCat == "C", "Chemical",
                                              ifelse(TreatCat == "F", "Fire",
                                                     ifelse(TreatCat == "M", "Mechanical", "Mechanical/Seeded"))))


ggplot(treated, aes(fill = as.factor(Cluster), x = TreatCat, y = as.factor(Cluster))) + geom_bar(position = "fill", stat = "identity") +
  scale_fill_manual(values = c("olivedrab3", "cyan",  "greenyellow", "royalblue4", "green3", "royalblue2",
                               "peru", "aquamarine3", "magenta2", "yellow3", "gray48", "black", "yellow" )) + 
  labs(title = "Vegetation clusters within treatments", x = "Treatment Type", y = "Proportion of Treatment", fill = "Vegetation Cluster") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16),  
        axis.title.x = element_text(face = "bold"), axis.title.y = element_text(face = "bold"),
        legend.title = element_text(size = 10, face = "bold"), legend.text = element_text(size = 10))






###### LOOK AT INDICATOR SPECIES WITHIN CLUSTERS
indval <- indval(fg.foliar, topmems$Cluster)
summary(indval)



# Ordination plots of highmems, treatments, etc. as factors
library(BiodiversityR)

oplot <- ordiplot(vegPCA, type = "none")
ordisymbol(oplot, analysis.table, factor = "TreatCat", legend.x = "topright", rainbow.colors = TRUE, cex = 0.9, bg = "gray")
ordispider(vegPCA, veg.fanny$clustering, col = "gray", label = T)
oplot <- ordiplot(vegPCA, type = "none")
analysis.table$MLRA <- as.factor(analysis.table$MLRA)
oplot <- ordiplot(vegPCA, type = "none")
ordisymbol(oplot, analysis.table, factor = "MLRA", legend.x = "topright", rainbow.colors = TRUE, cex = 0.9, bg = "gray")
ordispider(vegPCA, veg.fanny$clustering, col = "gray", label = T)



