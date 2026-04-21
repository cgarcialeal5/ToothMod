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


unique(d$URC)
unique(d$URLI)
