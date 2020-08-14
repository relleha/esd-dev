# Cluster on new soil vars
# 8/13/2020

names(analysis.table)

env.clust <- select(analysis.table, Clay15, Clay30, Eff0, Elevation, AvgPrecip, Slope, Depth, FinalPSC)
str(env.clust)
env.clust$FinalPSC <- as.factor(env.clust$FinalPSC)
env.clust.dist <- daisy(env.clust, metric = "gower", stand = TRUE)

envPCOA <- cmdscale(env.clust.dist)
ordiplot(envPCOA, type = "text")
stars(veg.fanny$membership, locatio = envPCOA, draw.segm = TRUE, add = TRUE, scale = FALSE, len = 0.12, 
      col.segments = colors)
fit <- envfit(envPCOA, env.clust, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
plot(fit, p.max = 0.05, col = "black", cex = 0.9)

# Plot with all assigned
analysis.table.assigned <- subset(analysis.table.assigned, analysis.table.assigned$PrimaryKey %in% analysis.table$PrimaryKey)
envPCOA <- cmdscale(env.clust.dist)
plot(envPCOA, type = "n")
points(envPCOA, pch = 16, cex = 2, col = colors[as.factor(analysis.table.assigned$Cluster)])
fit <- envfit(envPCOA, env.clust, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
plot(fit, p.max = 0.05, col = "black", cex = 0.9)


# Clustering
library(labdsv)
fg.KM.cascade <- cascadeKM(env.clust.dist, inf.gr = 3, sup.gr = 20, iter = 100, criterion = "ssi")
plot(fg.KM.cascade, sortg = TRUE)
# 13
env.fanny <- fanny(env.clust.dist, k = 13, memb.exp = 1.1, maxit = 1000)
env.fanny$coeff

# Build a dataframe of membership values
env.fanny.mems <- as.data.frame(env.fanny$membership)
env.fanny.mems <- env.fanny.mems %>%
  mutate_if(is.numeric, round, digits = 3)
# Ordination
clusplot(env.fanny, lines = 0, labels = 3, plotchar = FALSE, col.text = "black", cex.text = 0.9)

# Or, with ordiplot
colors <- c("blue3", "darkmagenta", "deeppink", "goldenrod1", "darkturquoise", "black", "lawngreen", "orangered",
            "peachpuff", "plum1", "saddlebrown", "lightskyblue3", "gray89")
# Plot colors
plot(1:13, 1:13, col= colors, pch= 19, cex=3, xlab="", ylab="")
axis(1, seq(0,13,1))
# Ordinate
ordiplot(envPCOA, main = "Soil Clusters")
stars(env.fanny$membership, locatio = envPCOA, draw.segm = TRUE, add = TRUE, scale = FALSE, len = 0.08, 
      col.segments = colors)
ordispider(envPCOA, env.fanny$clustering, col = "gray", label = T)
fit <- envfit(envPCOA, env.clust, perm = 999, na.rm = TRUE, choices = c(1, 2, 3))
plot(fit, p.max = 0.05, col = "red", cex = 1)


# Assign plots by top membership value
envtopmems <- env.fanny.mems %>%
  mutate(ID = rownames(env.fanny.mems)) %>%
  gather(Cluster, MemVal, V1:V13) %>%
  group_by(ID) %>%
  arrange(MemVal) %>%
  slice(which.max(MemVal)) %>%
  ungroup() %>%
  arrange(Cluster, MemVal)
envtopmems$ID <- as.numeric(envtopmems$ID)
analysis.table$ID <- as.numeric(analysis.table$ID)
envtopmems<- inner_join(envtopmems, analysis.table)


# Indicator species
library(indicspecies)
spgroups <- envtopmems$FinalPSC
spgroups

indval <- multipatt(fg.foliar, spgroups, control = how(nperm=999))
summary(indval)

# Try with labdsv
library(labdsv)
indval <- indval(fg.foliar, envtopmems$Cluster)
summary(indval)

# WRite to csv for partition
write.csv(envtopmems, "envtopmems.csv")

# Plots
ggplot(envtopmems, aes(x = as.factor(Cluster), y = Depth, fill = as.factor(Cluster))) + 
  geom_boxplot(color = "black", varwidth = TRUE) +
  scale_fill_manual(values = c("blue3", "darkmagenta", "deeppink", "goldenrod1", "darkturquoise", "black", 
                               "lawngreen", "orangered",
                               "peachpuff", "plum1", "saddlebrown", "lightskyblue3", "gray89")) 


# Summaries
envsums <- envtopmems %>%
  group_by(Cluster) %>%
  summarise()
