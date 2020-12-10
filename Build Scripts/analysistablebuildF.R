
# Build analysis table
analysis.table <- site.data.table %>%
  left_join(surface.clay) %>%
  left_join(surface.sand) %>%
  left_join(surf.frag.type) %>%
  left_join(surface.frags) %>%
  left_join(max.eff) %>%
  left_join(max.frags) %>%
  left_join(max.clay) %>%
  left_join(depth.restrict) %>%
  left_join(change.eff) %>%
  left_join(tpi) %>%
  left_join(surface.color) %>%
  left_join(fgroups.foliar) 


# Transform aspect to northness/eastness
analysis.table$Aspect <- as.numeric(as.character(analysis.table$Aspect))
analysis.table <- analysis.table %>%
  mutate(Northness = cos(Aspect), Eastness = sin(Aspect)) 

# Create classes for slope shape
analysis.table <- mutate(analysis.table, Slope_Shape = ifelse(Slope_Shape == "LC" | Slope_Shape == "CC" | Slope_Shape == "CV" | 
                                                                Slope_Shape == "CL", 1,
                                                              ifelse(Slope_Shape == "VV" | Slope_Shape == "LV" | Slope_Shape == "VL" |
                                                                       Slope_Shape == "VC", 2, 3)))


# Add texture
analysis.table <- left_join(analysis.table, surface.texture)

write.csv(analysis.table, "analysis.table.csv")