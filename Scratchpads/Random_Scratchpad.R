## Other option to just identify all patterns for each quadrant
library(dplyr)

individual_patterns <- d %>%
  select(ID, sex, burial, location, time_period) %>%
  left_join(
    up_s %>% select(ID, upper_pattern = pattern),
    by = "ID"
  ) %>%
  left_join(
    lo_s %>% select(ID, lower_pattern = pattern),
    by = "ID"
  ) %>%
  left_join(
    le_s %>% select(ID, left_pattern = pattern),
    by = "ID"
  ) %>%
  left_join(
    ri_s %>% select(ID, right_pattern = pattern),
    by = "ID"
  ) %>%
  distinct() %>%
  arrange(ID)


all_four_patterns <- individual_patterns %>%
  filter(
    !is.na(upper_pattern),
    !is.na(lower_pattern),
    !is.na(left_pattern),
    !is.na(right_pattern)
  )

horizontal_symmetry <- individual_patterns %>%
  filter(
    !is.na(upper_pattern),
    !is.na(lower_pattern))

vertical_symmetry <- individual_patterns %>%
  filter(
    !is.na(left_pattern),
    !is.na(right_pattern)
  )
quadrant_patterns <- d %>%
  transmute(
    ID, sex, burial, location, time_period,
    
    upper_right = 
      paste(
      if_else(is.na(URCI), "NA", URCI),
      if_else(is.na(URLI), "NA", URLI),
      if_else(is.na(URC),  "NA", URC),
      sep = "-"
    ),
    
    upper_left = 
      paste(
      if_else(is.na(ULCI), "NA", ULCI),
      if_else(is.na(ULLI), "NA", ULLI),
      if_else(is.na(ULC),  "NA", ULC),
      sep = "-"
    ),
    
    lower_right = paste(
      if_else(is.na(LRCI), "NA", LRCI),
      if_else(is.na(LRLI), "NA", LRLI),
      if_else(is.na(LRC),  "NA", LRC),
      sep = "-"
    ),
    
    lower_left = paste(
      if_else(is.na(LLCI), "NA", LLCI),
      if_else(is.na(LLLI), "NA", LLLI),
      if_else(is.na(LLC),  "NA", LLC),
      sep = "-"
    )) %>%
  mutate(
    across(
      c(upper_right, upper_left, lower_right, lower_left),
      ~ na_if(., "NA-NA-NA")
    )
  )
  
upper_lower_patterns <- d %>%
  transmute(
    ID, sex, burial, location, time_period,
    
    upper_half = if_else(
      is.na(ULC) & is.na(ULLI) & is.na(ULCI) &
      is.na(URCI) & is.na(URLI) & is.na(URC),
      NA_character_,
      paste(
      # Upper Left → Midline → Right
      if_else(is.na(ULC),  "NA", ULC),
      if_else(is.na(ULLI), "NA", ULLI),
      if_else(is.na(ULCI), "NA", ULCI),
      if_else(is.na(URCI), "NA", URCI),
      if_else(is.na(URLI), "NA", URLI),
      if_else(is.na(URC),  "NA", URC),
      sep = "-"
    )),
    
    lower_half = if_else(
      is.na(LLC) & is.na(LLLI) & is.na(LLCI) &
      is.na(LRCI) & is.na(LRLI) & is.na(LRC),
      NA_character_,
      paste(
      # Lower Left → Midline → Right
      if_else(is.na(LLC),  "NA", LLC),
      if_else(is.na(LLLI), "NA", LLLI),
      if_else(is.na(LLCI), "NA", LLCI),
      if_else(is.na(LRCI), "NA", LRCI),
      if_else(is.na(LRLI), "NA", LRLI),
      if_else(is.na(LRC),  "NA", LRC),
      sep = "-"
    ))
  )
## SAVE TABLES JUT IN CASE
write.csv(up_patterns, "Maxillary_Pattern_Frequencies.csv", row.names = FALSE)
write.csv(lo_patterns, "Mandible_Pattern_Frequencies.csv", row.names = FALSE)
write.csv(le_patterns, "Left_Vertical_Pattern_Frequencies.csv", row.names = FALSE)
write.csv(ri_patterns, "Right_Vertical_Pattern_Frequencies.csv", row.names = FALSE)
write.csv(quadrant_patterns, "ModificationPatternByQuadrant.csv", row.names = FALSE)
write.csv(d, "CleanData.csv", row.names = FALSE)