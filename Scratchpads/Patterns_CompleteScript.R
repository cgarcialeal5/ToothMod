#PRELIMS
library(stringr)
library(tidyr)
library(tidyverse)
library(dplyr)
library(tibble)
library(janitor)
library(arules)
library(arulesViz)
library(kableExtra)

#DATA INPUT
Teeth <- "C:/Users/cglea/OneDrive/UT-Austin/Repos/ToothMod/Data/TeethModificationInventory.csv"
t <- read_csv(Teeth, col_names = TRUE)

#INITIAL CLEAN DATA
tooth_cols <- c(
  "URC","URLI","URCI","ULCI","ULLI","ULC",
  "LRC","LRLI","LRCI","LLCI","LLLI","LLC",
  "URP1","ULP1"
)
d <- t %>%
  select(-"ID")
d <- d %>%
  rename(
    ID = "#",
    cat_no = "Catalogue #s",
    URC  = "Canino Superior Derecho",
    URLI = "Incisivo Lateral Superior Derecho",
    URCI = "Incisivo Central Superior Derecho",
    ULCI = "Incisivo Central Superior Izquierdo",
    ULLI = "Incisivo Lateral Superior Izquierdo",
    ULC  = "Canino Superior Izquierdo",
    
    LRC  = "Canino Inferior Derecho",
    LRLI = "Incisivo Lateral Inferior Derecho",
    LRCI = "Incisivo Central Inferior Derecho",
    LLCI = "Incisivo Central Inferior Izquierdo",
    LLLI = "Incisivo Lateral Inferior Izquierdo",
    LLC  = "Canino Inferior Izquierdo",
    
    URP1 = "Primer Premolar Superior Derecho",
    ULP1 = "Primer Premolar Superior Izquierdo",
    
    location = "Location",
    burial = "Burial Found In",
    time_period = "Time Period",
    sex = "Sex",
    n_teeth = "# of Teeth",
    romero_year = "Romero Archive Year"
  ) %>%
  
  mutate(across(where(is.character), ~ na_if(., "-"))) %>%
  mutate(across(all_of(tooth_cols), ~ str_trim(.))) %>%
  mutate(across(all_of(tooth_cols), ~ str_to_upper(.)))

#CLEAN SOCIAL VARIABLES
d_clean <- d %>%
  mutate(
    sex = str_to_lower(sex),
    sex = case_when(
      str_detect(sex, "^f") ~ "F",
      str_detect(sex, "^m") ~ "M",
      TRUE ~ NA_character_
    ),
    
    location = str_to_lower(location),
    location = case_when(
      str_detect(location, "tlatilco") ~ "Tlatilco",
      str_detect(location, "teotihuacan") ~ "Teotihuacan",
      str_detect(location, "tlatelolco") ~ "Tlatelolco",
      str_detect(location, "palenque") ~ "Palenque",
      str_detect(location, "jaina") ~ "Jaina",
      str_detect(location, "zaachila") ~ "Zaachila",
      str_detect(location, "yagul") ~ "Yagul",
      str_detect(location, "valle nacional") ~ "Valle Nacional",
      str_detect(location, "huapalcalco") ~ "Huapalcalco",
      str_detect(location, "huasteca") ~ "Huasteca",
      str_detect(location, "occidente") ~ "Occidente",
      str_detect(location, "veracruz") ~ "Veracruz",
      str_detect(location, "chiapas") ~ "Chiapas",
      str_detect(location, "oaxaca") ~ "Oaxaca",
      str_detect(location, "araro") ~ "Michoacan",
      str_detect(location, "jiquipilas") ~ "Jiquipilas",
      str_detect(location, "potosi") ~ "San Luis Potosi",
      str_detect(location, "puebla") ~ "Puebla",
      str_detect(location, "tanquian") ~ "San Luis Potosi",
      TRUE ~ str_to_title(location)
    ),

      time_period = str_to_lower(time_period),
      time_period = str_squish(time_period),
      time_period = case_when(
            str_detect(time_period, "pre") ~ "Preclassic",
            str_detect(time_period, "post") ~ "Postclassic",
            str_detect(time_period, "clas") ~ "Classic",
            str_detect(time_period, "conquista") ~ "Conquest",
        TRUE ~ NA_character_
  )
    )

write.csv(d_clean, "Results/Data_Clean.csv", row.names = FALSE)

#CREATE FUNCTION TO RECOGNIZE SYMMETRY
symmetry_tables <- function(data,
                            side1_canine, side2_canine,
                            side1_lat, side2_lat,
                            side1_cen, side2_cen,
                            id_cols = c("ID", "sex", "location", "time_period")){
  same_mod_type <- function(a, b){
    if(is.na(a) | is.na(b)) {
      return(NA)
    }
    a == b
  }
  
  pair_table <- data %>%
    transmute(
      across(all_of(id_cols)),
      a_canine = .data[[side1_canine]],
      b_canine = .data[[side2_canine]],
      canine = mapply(same_mod_type, .data[[side1_canine]], .data[[side2_canine]]),
      a_lat_incisor = .data[[side1_lat]],
      b_lat_incisor = .data[[side2_lat]],
      lat_incisor = mapply(same_mod_type, .data[[side1_lat]], .data[[side2_lat]]),
      a_cen_incisor = .data[[side1_cen]],
      b_cen_incisor = .data[[side2_cen]],
      cen_incisor = mapply(same_mod_type, .data[[side1_cen]], .data[[side2_cen]])
    )
  
  sym_table <- pair_table %>%
    rowwise() %>%
    filter(
      any(c_across(c(canine, lat_incisor, cen_incisor)) == TRUE, na.rm = TRUE) &
        !any(c_across(c(canine, lat_incisor, cen_incisor)) == FALSE, na.rm = TRUE)
    ) %>%
    ungroup() %>%
    mutate(
      pattern = paste(
        if_else(is.na(a_canine) | is.na(b_canine), "NA", a_canine),
        if_else(is.na(a_lat_incisor) | is.na(b_lat_incisor), "NA", a_lat_incisor),
        if_else(is.na(a_cen_incisor) | is.na(b_cen_incisor), "NA", a_cen_incisor),
        sep = "-"
      )
    )
  
  pattern_counts <- sym_table %>%
    count(pattern, sort = TRUE)
  
  list(
    pairs = pair_table,
    symmetric = sym_table,
    pattern_counts = pattern_counts
  )
}

#GETTING UP_S FOR MAXILLARY SYMMETRY
up <- symmetry_tables(
  data = d_clean,
  side1_canine = "URC",
  side2_canine = "ULC",
  side1_lat = "URLI",
  side2_lat = "ULLI",
  side1_cen = "URCI",
  side2_cen = "ULCI"
)

up_s <- up$symmetric

#GETTING LO_S FOR MANDIBULAR SYMMETRY
lo <- symmetry_tables(
  data = d_clean,
  side1_canine = "LRC",
  side2_canine = "LLC",
  side1_lat = "LRLI",
  side2_lat = "LLLI",
  side1_cen = "LRCI",
  side2_cen = "LLCI"
)

lo_s <- lo$symmetric


# QUADRANT PATTERNS (CI-LI-C) for max_right, max_left, mand_right, mand_left
quadrant_patterns <- d_clean %>%
  transmute(
    ID, sex, location, time_period,
    
    # MAXILLARY LEFT (UL)
    max_left = if_else(
      is.na(ULCI) & is.na(ULLI) & is.na(ULC),
      NA_character_,
      paste(
        if_else(is.na(ULCI), "NA", ULCI),
        if_else(is.na(ULLI), "NA", ULLI),
        if_else(is.na(ULC),  "NA", ULC),
        sep = "-"
      )
    ),
    
    # MAXILLARY RIGHT (UR)
    max_right = if_else(
      is.na(URCI) & is.na(URLI) & is.na(URC),
      NA_character_,
      paste(
        if_else(is.na(URCI), "NA", URCI),
        if_else(is.na(URLI), "NA", URLI),
        if_else(is.na(URC),  "NA", URC),
        sep = "-"
      )
    ),
    
    # MANDIBULAR LEFT (LL)
    mand_left = if_else(
      is.na(LLCI) & is.na(LLLI) & is.na(LLC),
      NA_character_,
      paste(
        if_else(is.na(LLCI), "NA", LLCI),
        if_else(is.na(LLLI), "NA", LLLI),
        if_else(is.na(LLC),  "NA", LLC),
        sep = "-"
      )
    ),
    
    # MANDIBULAR RIGHT (LR)
    mand_right = if_else(
      is.na(LRCI) & is.na(LRLI) & is.na(LRC),
      NA_character_,
      paste(
        if_else(is.na(LRCI), "NA", LRCI),
        if_else(is.na(LRLI), "NA", LRLI),
        if_else(is.na(LRC),  "NA", LRC),
        sep = "-"
      )
    )
  ) %>%
  select(
    ID,
    sex,
    location,
    time_period,
    max_right,
    max_left,
    mand_right,
    mand_left
  )

write.csv(quadrant_patterns, "Results/Quadrant_Patterns.csv", row.names = FALSE)


#QUAD FREQUENCIES
quad_freq <- quadrant_patterns %>%
  # reshape to long format
  pivot_longer(
    cols = c(max_right, max_left, mand_right, mand_left),
    names_to = "quadrant",
    values_to = "quad_pattern"
  ) %>%
  
  # remove missing patterns
  filter(!is.na(quad_pattern)) %>%
  
  # count by pattern and quadrant
  count(quad_pattern, quadrant) %>%
  
  # reshape back to wide
  pivot_wider(
    names_from = quadrant,
    values_from = n,
    values_fill = 0
  ) %>%
  
  # rename columns to desired format
  rename(
    right_max_n = max_right,
    left_max_n = max_left,
    right_mand_n = mand_right,
    left_mand_n = mand_left
  ) %>%
  
  # add total count
  mutate(
    total_n = right_max_n + left_max_n + right_mand_n + left_mand_n
  ) %>%
  
  # sort by total
  arrange(desc(total_n)) %>%
  
  select(
    quad_pattern,
    right_max_n,
    left_max_n,
    right_mand_n,
    left_mand_n,
    total_n
  )

# save
write.csv(quad_freq, "Results/Quadrant_Frequencies.csv", row.names = FALSE)




#MAXILLARY PATTERNS AND FREQUENCIES
maxillary_patterns <- d_clean %>%
  transmute(
    ID, sex, location, time_period,
    
    max_pattern = if_else(
      ID %in% up_s$ID,
      
      paste(
        if_else(is.na(URC),  "NA", URC),
        if_else(is.na(URLI), "NA", URLI),
        if_else(is.na(URCI), "NA", URCI),
        if_else(is.na(ULCI), "NA", ULCI),
        if_else(is.na(ULLI), "NA", ULLI),
        if_else(is.na(ULC),  "NA", ULC),
        sep = "-"
      ),
      
      NA_character_
    )
  )

write.csv(maxillary_patterns, "Results/Maxillary_Patterns.csv", row.names = FALSE)

maxillary_freq <- maxillary_patterns %>%
  filter(!is.na(max_pattern)) %>%
  count(max_pattern, sort = TRUE)
write.csv(maxillary_freq, "Results/Maxillary_Frequencies.csv", row.names = FALSE)


#MANDIBULAR PATTERNS AND FREQUENCIES
mandibular_patterns <- d_clean %>%
  transmute(
    ID, sex, location, time_period,
    
    mand_pattern = if_else(
      ID %in% lo_s$ID,
      paste(
        if_else(is.na(LRC),  "NA", LRC),
        if_else(is.na(LRLI), "NA", LRLI),
        if_else(is.na(LRCI), "NA", LRCI),
        if_else(is.na(LLCI), "NA", LLCI),
        if_else(is.na(LLLI), "NA", LLLI),
        if_else(is.na(LLC),  "NA", LLC),
        sep = "-"
      ),
      NA_character_
    )
  )

write.csv(mandibular_patterns, "Results/Mandibular_Patterns.csv", row.names = FALSE)

mandibular_freq <- mandibular_patterns %>%
  filter(!is.na(mand_pattern)) %>%
  count(mand_pattern, sort = TRUE)
write.csv(mandibular_freq, "Results/Mandibular_Frequencies.csv", row.names = FALSE)


#JAW PATTERNS ALL (SYMMETRICAL AND NOT SYMMETRICAL)
jaw_patterns_all <- d_clean %>%
  transmute(
    ID, sex, location, time_period,
    
    # MAXILLARY (RC-RLI-RCI-LCI-LLI-LC)
    max_pattern = if_else(
      is.na(URC) & is.na(URLI) & is.na(URCI) &
        is.na(ULCI) & is.na(ULLI) & is.na(ULC),
      NA_character_,
      paste(
        if_else(is.na(URC),  "NA", URC),
        if_else(is.na(URLI), "NA", URLI),
        if_else(is.na(URCI), "NA", URCI),
        if_else(is.na(ULCI), "NA", ULCI),
        if_else(is.na(ULLI), "NA", ULLI),
        if_else(is.na(ULC),  "NA", ULC),
        sep = "-"
      )
    ),
    
    # MANDIBULAR (RC-RLI-RCI-LCI-LLI-LC)
    mand_pattern = if_else(
      is.na(LRC) & is.na(LRLI) & is.na(LRCI) &
        is.na(LLCI) & is.na(LLLI) & is.na(LLC),
      NA_character_,
      paste(
        if_else(is.na(LRC),  "NA", LRC),
        if_else(is.na(LRLI), "NA", LRLI),
        if_else(is.na(LRCI), "NA", LRCI),
        if_else(is.na(LLCI), "NA", LLCI),
        if_else(is.na(LLLI), "NA", LLLI),
        if_else(is.na(LLC),  "NA", LLC),
        sep = "-"
      )
    )
  )
write.csv(jaw_patterns_all, "Results/Jaw_Patterns_All.csv", row.names = FALSE)


#COMPLETE JAW SYMMETRY
jaw_symmetry <- jaw_patterns_all %>%
  mutate(
    jaw_relation = case_when(
      ID %in% up_s$ID & ID %in% lo_s$ID & max_pattern == mand_pattern ~ "Both symmetrical, same",
      ID %in% up_s$ID & ID %in% lo_s$ID & max_pattern != mand_pattern ~ "Both symmetrical, different",
      ID %in% up_s$ID & !(ID %in% lo_s$ID) ~ "Maxillary symmetry",
      !(ID %in% up_s$ID) & ID %in% lo_s$ID ~ "Mandibular symmetry",
      TRUE ~ "Not symmetrical"
    )
  )
write.csv(jaw_symmetry, "Results/Jaw_Symmetry.csv", row.names = FALSE)

#MASTER TABLE FOR ANALYSIS
analysis_df <- d_clean %>%
  select(ID, sex, location, time_period) %>%
  
  left_join(
    quadrant_patterns %>%
      select(ID, max_right, max_left, mand_right, mand_left),
    by = "ID"
  ) %>%
  
  left_join(
    jaw_patterns_all %>%
      select(ID, max_pattern, mand_pattern),
    by = "ID"
  ) %>%
  
  left_join(
    jaw_symmetry %>%
      select(ID, jaw_relation),
    by = "ID"
  )
write.csv(analysis_df, "Results/Analysis_Master_Table.csv", row.names = FALSE)


