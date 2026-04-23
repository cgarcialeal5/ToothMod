# Loading Data
Teeth <- "C:/Users/cglea/OneDrive/UT-Austin/Repos/ToothMod/Data/TeethModificationInventory.csv"
d <- read_csv(Teeth, col_names = TRUE)

# Clean up
## Remove ID
d <- d %>%
  select(-"ID")
## Change Column Name 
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
## Change "-" values to "NA"
  mutate(across(where(is.character), ~ na_if(., "-")))

# Check and fix consistency in modification style codes
tooth_cols <- c(
  "URC","URLI","URCI","ULCI","ULLI","ULC",
  "LRC","LRLI","LRCI","LLCI","LLLI","LLC",
  "URP1","ULP1"
)
d <- d %>%
  mutate(across(all_of(tooth_cols), ~ str_trim(.))) %>%
  mutate(across(all_of(tooth_cols), ~ str_to_upper(.)))

###Check unique codes on two teeth
unique(d$URC)
unique(d$URLI)


# METHOD START: MANUAL ANALYSIS OF ONE SYMMETRIC EXAMPLE
## Test first with only one: Upper right = Upper left 
### Create a helper function
same_mod_type <- function(a,b){
  if(is.na(a) | is.na(b)){
    return(NA)
  }
  a == b
}

### Create a comparison table
up <- d %>%
  transmute(
    ID, sex, burial, location,
    
    URC, ULC,
    canine = mapply(same_mod_type, URC, ULC),
    
    URLI, ULLI,
    lat_incisor = mapply(same_mod_type, URLI, ULLI),
    
    URCI, ULCI,
    cen_incisor = mapply(same_mod_type, URCI, ULCI)
  )

### Extract symmetric individuals (us = upper symmetry)
us <- up %>%
  rowwise() %>%
  filter(
    any(c_across(c(canine, lat_incisor, cen_incisor)) == TRUE, na.rm = TRUE) &
    !any(c_across(c(canine, lat_incisor, cen_incisor)) == FALSE, na.rm = TRUE)
  ) %>%
  ungroup()

### Check results
nrow(up)
nrow(us)
View(us)

### Identify Patterns
us <- us %>%
  mutate(
    pattern = paste(
      if_else(is.na(URCI) | is.na(ULCI), "NA", URCI),
      if_else(is.na(URLI) | is.na(ULLI), "NA", URLI),
      if_else(is.na(URC) | is.na(ULC), "NA", URC),
      sep = "-"
    )
  )

### Count each different pattern that was identified
us_patterns <- us %>%
  count(pattern, sort = TRUE)



# NOW THAT THE TRIAL WORKED, CREATE A FUNCTION THAT IS REUSABLE

symmetry_tables <- function(data,
                            side1_canine, side2_canine,
                            side1_lat, side2_lat,
                            side1_cen, side2_cen,
                            id_cols = c("ID", "sex", "burial", "location")){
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
      cen_incisor = mapply(same_mod_type, .data[[side1_cen]], .data[[side2_cen]]),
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


## Try new function with same variables
upper_results <- symmetry_tables(
  data = d,
  side1_canine = "URC",
  side2_canine = "ULC",
  side1_lat = "URLI",
  side2_lat = "ULLI",
  side1_cen = "URCI",
  side2_cen = "ULCI"
)

up_func <- upper_results$pairs
us_func <- upper_results$symmetric
pattern_func <- upper_results$pattern_counts




all_codes <- d %>%
  select(all_of(tooth_cols)) %>%
  unlist() %>%
  unique() %>%
  sort()
view(all_codes)



