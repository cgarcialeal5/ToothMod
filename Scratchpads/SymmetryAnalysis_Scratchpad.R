# Analysis 1: Upper Quadrants
## Generate analysis
up <- symmetry_tables(
  data = d,
  side1_canine = "URC",
  side2_canine = "ULC",
  side1_lat = "URLI",
  side2_lat = "ULLI",
  side1_cen = "URCI",
  side2_cen = "ULCI"
)
## Extract tables
up_c <- up$pairs
up_s <- up$symmetric
up_patterns <- up$pattern_counts

# Analysis 2: Lower Quadrants
## Generate analysis
lo <- symmetry_tables(
  data = d,
  side1_canine = "LRC",
  side1_lat =  "LRLI",
  side1_cen =  "LRCI",
  side2_canine =  "LLC",
  side2_lat =  "LLLI",
  side2_cen =  "LLCI"
)
## Extract tables
lo_c <- lo$pairs
lo_s <- lo$symmetric
lo_patterns <- lo$pattern_counts

# Analysis 3: Right Quadrants
## Generate analysis
ri <- symmetry_tables(
  data = d,
  side1_canine = "URC",
  side1_lat =  "URLI",
  side1_cen =  "URCI",
  side2_canine =  "LRC",
  side2_lat =  "LRLI",
  side2_cen =  "LRCI"
)
## Extract tables
ri_c <- ri$pairs
ri_s <- ri$symmetric
ri_patterns <- ri$pattern_counts

# Analysis 4: Left Quadrants
## Generate analysis
le <- symmetry_tables(
  data = d,
  side1_canine = "ULC",
  side1_lat =  "ULLI",
  side1_cen =  "ULCI",
  side2_canine =  "LLC",
  side2_lat =  "LLLI",
  side2_cen =  "LLCI"
)
## Extract tables
le_c <- le$pairs
le_s <- le$symmetric
le_patterns <- le$pattern_counts

# Summary of the results
sym_summary <- tibble(
  comparison = c("Upper", "Lower", "Right", "Left"),
  sym_individuals = c(
    nrow(up_s),
    nrow(lo_s),
    nrow(ri_s),
    nrow(le_s)
  ),
  unique_patterns = c(
    nrow(up_patterns),
    nrow(lo_patterns),
    nrow(ri_patterns),
    nrow(le_patterns)
  ),
  most_common_pattern = c(
    up_patterns$pattern[1],
    lo_patterns$pattern[1],
    ri_patterns$pattern[1],
    le_patterns$pattern[1]
  )
)










