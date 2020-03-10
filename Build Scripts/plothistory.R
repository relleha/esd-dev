# Compiling plot histories

setwd("C:\\Users\\aheller\\Desktop\\ESDs\\R\\riogrande-esds\\Working Tables")



library(tidyverse)
library(tidyr)


# Vegetation treatments
# Read in treatment data
library(lubridate)
treats <- read.csv("treats.csv")
treats$EstablishD <- format(as.Date(treats$EstablishD, format = "%m/%d/%Y"), "%Y")
treats$EstablishD <- as.numeric(treats$EstablishD)
treats$TreatType <- as.character(treats$TreatType)
treats <- treats %>%
  select(-FID) %>%
  mutate(TimeSince = EstablishD - TreatDate) %>%
  select(-EstablishD, -LinkedId) 

# Add mechanical, chemical, none categories
unique(treats$TreatType)
treats <- mutate(treats, TreatCat = ifelse(TreatType == "ShaveSeed" | TreatType == "DiscSeed" | TreatType == "DiscSeed " | TreatType == "Disc Seed" |
                                             TreatType == "DiscSeed Brushhog", "MS",
                                           ifelse(TreatType == "Brushhog " | TreatType == "Disc Brushhog" | TreatType == "Disc", "M",
                                                  ifelse(TreatType == "ThinBurn" | TreatType == "DrillSeed Burn", "F",
                                                         ifelse(TreatType == "Teb", "C", "N")))))

write.csv(treats, "treats.clean.csv")

# Grazing history
# Read in full TAFO allotment list
allotstudy <- read.csv("allotments.study.csv")
allots <- read.csv("allots.csv")
str(allots)
str(allotstudy)

# Rename variables
allots <- select(allots, Allotment, Pasture = Bill.Pasture, Billed = Bill.Livestock.Number,
                 Kind = Bill.Livestock.Kind, Date = Bill.Begin.Date, BillPct = Bill...PL, 
                 AUMsBilled = Bill.AUMs, Status = Bill.Type.Use.Cd)
# Remove characters and extra 00s
allots$Allotment <- substring(allots$Allotment, 5)
str(allots)
allots$Allotment <- as.integer(allots$Allotment)
# Subset allotments to study area
allots <- subset(allots, allots$Allotment %in% allotstudy$ALLOT_NO)
unique(allots$Allotment)

# Add missing dates
# First subset dates to year only
allots$Date <- as.Date(allots$Date, format = "%m/%d/%Y")
allots$Date <- as.numeric(format(allots$Date, "%Y"))
allots$Date[allots$Date ==""] <- NA
allots <- fill(allots, Date, .direction = "down")

# Fill pasture column or remove pasture?
allots <- fill(allots, Pasture, .direction = )

allots <- arrange(allots, Allotment, Date)

allots.n <- filter(allots, Status == "N")

allots.n <- arrange(allots.n, Allotment, Date)

n.count <- allots.n %>%
  group_by(Allotment, Billed) %>%
  summarise(count = n())

