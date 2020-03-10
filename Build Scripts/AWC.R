# Code for calculating AWC, modified from Jeb Williamson's Mongolia ESD AWC Code

library(soiltexture)
library(tidyverse)

# Create data points corresponding to all possible whole number combinations of percent clay, silt, and sand
cases <- expand.grid(1:100, 1:100)
colnames(cases) <- c("CLAY", "SILT")
cases$total <- cases$CLAY + cases$SILT
cases.sub <- cases[cases$total <= 100,]
cases.sub$SAND <- 100-cases.sub$total
textures <- cases.sub[c("CLAY", "SILT", "SAND")]

# Assign USDA texture class names to each point
class <- TT.points.in.classes(textures, "USDA.TT", "t")

# Determine which points lie at the boundary between classes and subset those not on a boundary
class.pos <- TT.points.in.classes(textures, "USDA.TT", "n")
class.edge <- apply(class.pos, 1, max)
texture.class <- data.frame(textures, class)
texture.class.sub <- texture.class[class.edge == 1,]

# Compute class midpoints
class.mean <- aggregate(texture.class.sub[c("CLAY", "SILT", "SAND")], by=list(texture.class.sub$class), mean)
class.mean.round <- round(class.mean[c("CLAY", "SILT", "SAND")])

# Plot texture triangle with class midpoints
TT.plot(NULL, class.mean[c("CLAY", "SILT", "SAND")], css.lab=c(main=c("Clay (%)", "Silt (%)", "Sand (%)")), lwd.lab = 1, cex=1, cex.main=0.9, cex.axis=0.7, cex.lab=0.9, pch=16, col="black", lwd.axis=1, class.sys="USDA.TT", class.lab.show="none", new.mar=c(2,1,1.5,1)) 

# Helper function
awc.wrapper <- function(series){
  s <- as.numeric(series[3])
  c <- as.numeric(series[1])
  
  return(awc(s,c))
}

# Function to compute awc
awc <- function(pctsand, pctclay){
  acoef <- exp(-4.396-0.0715*pctclay-0.000488*(pctsand^2)-0.00004285*(pctsand^2)*pctclay)
  bcoef <- -3.14-0.00222*(pctclay^2)-0.00003484*(pctsand^2)*pctclay
  sat <- 0.332-0.0007251*pctsand+0.1276*log10(pctclay)
  
  wp.raw <- (15.0/acoef)^(1.0/bcoef)
  fc.raw <- (0.333/acoef)^(1.0/bcoef)
  ksat.raw <- exp((12.012-0.0755*pctsand)+(-3.895+0.03671*pctsand-0.1103*pctclay+0.00087546*(pctclay^2))/sat)
  bd.raw <- (1-sat)*2.65
  awc.raw <- fc.raw - wp.raw
  
  return(c(wp.raw, fc.raw, ksat.raw, bd.raw, awc.raw))
}

# Compute awc
awc.results <- apply(class.mean.round, 1, awc.wrapper)

# Format results
awc.results.t <- t(awc.results)
colnames(awc.results.t) <- c("wiltpt", "fieldc", "ksat", "bulkd", "awc")
texture.class.mp <- data.frame(class.mean[1], class.mean.round)
texture.class.awc <- data.frame(texture.class.mp, awc.results.t)

####### End Jeb's Code

# Calculate AWC for each horizon based on texture

AWC.percents <- soil.data.table
AWC.percents <- mutate(AWC.percents, AWCEst= ifelse(Texture=="COS" | Texture=="S", 0.07245468,
                                                    ifelse(Texture=="LCOS" | Texture=="LFS" | Texture=="LS", 0.08487086,
                                                           ifelse(Texture=="SC", 0.09573519,
                                                                  ifelse(Texture=="SCL", 0.09654914,
                                                                         ifelse(Texture=="COSL" | Texture=="FSL" | Texture=="SL" | Texture=="VFSL", 0.10670923,
                                                                                ifelse(Texture=="C", 0.12658014,
                                                                                       ifelse(Texture=="L", 0.13663598,
                                                                                              ifelse(Texture=="CL", 0.13870157,
                                                                                                     ifelse(Texture=="SIC", 0.16242865,
                                                                                                            ifelse(Texture=="SICL", 0.17362045,
                                                                                                                   ifelse(Texture=="SIL", 0.1797128, NA))))))))))))
AWC.percents <- AWC.percents %>%
  select(PrimaryKey, HorizonDepthUpper, AWCEst)



# Correct for fragments
all.frags <- soil.data.table %>%
  group_by(PrimaryKey) %>%
  mutate(HZDepth = HorizonDepthLower - HorizonDepthUpper) %>%
  mutate(HZDepthCorrected = HZDepth - (TotalFragments / 100)) %>%
  select(PrimaryKey, HorizonDepthUpper, Texture, TotalFragments, HZDepth, HZDepthCorrected)

AWC.percents <- full_join(all.frags, AWC.percents)

# Use equations 1 and 2 from Mongolia ESD AWC code to calculate a sum of AWC for each plot
AWC.percents <- mutate(AWC.percents, AWCTC = AWCEst * HZDepth * (1-(TotalFragments/100)))
AWC.final <- aggregate(AWC.percents$AWCTC, by=list(PrimaryKey=AWC.percents$PrimaryKey), FUN=sum)
names(AWC.final)[names(AWC.final)=="x"] <- "AWC"

write.table(AWC.final, "C:/Users/aheller/Desktop/ESDs/R/Working Tables/AWC.final.csv", sep=",")
