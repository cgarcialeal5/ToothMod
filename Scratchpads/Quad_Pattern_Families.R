# BUILD FUNCTIONS
get_quad_structure <- function(ci, li, c) {
  present <- !is.na(c(ci, li, c))
  
  case_when(
    all(!present) ~ NA_character_,
    present[1] & !present[2] & !present[3] ~ "CI-only",
    !present[1] & present[2] & !present[3] ~ "LI-only",
    !present[1] & !present[2] & present[3] ~ "C-only",
    present[1] & present[2] & !present[3] ~ "CI+LI",
    present[1] & !present[2] & present[3] ~ "CI+C",
    !present[1] & present[2] & present[3] ~ "LI+C",
    present[1] & present[2] & present[3] ~ "All-three"
  )
}

get_letter_profile <- function(ci, li, c) {
  vals <- c(ci, li, c)
  vals <- vals[!is.na(vals)]
  
  if (length(vals) == 0) return(NA_character_)
  
  letters <- str_extract(vals, "^[A-Z]")
  uletters <- sort(unique(letters))
  
  if (length(uletters) == 1) {
    return(uletters)
  } else {
    return(paste0("mixed_", paste(uletters, collapse = "")))
  }
}

make_quad_family <- function(ci, li, c) {
  vals <- c(ci, li, c)
  n_obs <- sum(!is.na(vals))
  
  structure <- get_quad_structure(ci, li, c)
  letter_profile <- get_letter_profile(ci, li, c)
  
  if (is.na(structure)) 
    return(NA_character_)
  
  if (n_obs == 2 && !is.na(letter_profile) && !str_detect(letter_profile, "^mixed_")) {
    return(paste0("All-three_", letter_profile))
  }
  
  if (n_obs == 3) {
    return(paste0("All-three_", letter_profile))
  }
  
  return(paste0(structure, "_", letter_profile))
}


#GET QUAD STRUCTURE


  
#QUADRANT TABLE WITH FAMILIES
quadrant_family_long <- quadrant_patterns %>%
  pivot_longer(
    cols = c(max_right, max_left, mand_right, mand_left),
    names_to = "quadrant",
    values_to = "quad_pattern"
  ) %>%
  separate(
    quad_pattern,
    into = c("ci_code", "li_code", "c_code"),
    sep = "-",
    remove = FALSE,
    fill = "right"
  ) %>%
  mutate(
    across(c(ci_code, li_code, c_code), ~ na_if(., "NA"))
  ) %>%
  rowwise() %>%
  mutate(
    exact_structure = get_quad_structure(ci_code, li_code, c_code),
    letter_profile = get_letter_profile(ci_code, li_code, c_code),
    quad_family = make_quad_family(ci_code, li_code, c_code),
    one_na_grouped = case_when(
      sum(!is.na(c(ci_code, li_code, c_code))) == 2 &
        !is.na(letter_profile) &
        !str_detect(letter_profile, "^mixed_") ~ TRUE,
      TRUE ~ FALSE
    )
  ) %>%
  ungroup()


#FAMILY LOOKUP TABLE
quadrant_family_lookup <- quadrant_family_long %>%
  distinct(
    quad_pattern,
    exact_structure,
    letter_profile,
    quad_family,
    one_na_grouped
  ) %>%
  filter(!is.na(quad_pattern)) %>%
  arrange(quad_family, quad_pattern)

write.csv(quadrant_family_lookup, "Results/PatternFamilies/Quadrant_Family_Lookup.csv", row.names = FALSE)


#FAMILY FREQUENCIES BY QUADRANT AND TOTAL
quadrant_family_freq <- quadrant_family_long %>%
  filter(!is.na(quad_family)) %>%
  count(quad_family, quadrant) %>%
  pivot_wider(
    names_from = quadrant,
    values_from = n,
    values_fill = 0
  ) %>%
  rename(
    right_max_n = max_right,
    left_max_n = max_left,
    right_mand_n = mand_right,
    left_mand_n = mand_left
  ) %>%
  mutate(
    total_n = right_max_n + left_max_n + right_mand_n + left_mand_n
  ) %>%
  arrange(desc(total_n)) %>%
  select(
    quad_family,
    right_max_n,
    left_max_n,
    right_mand_n,
    left_mand_n,
    total_n
  )
write.csv(quadrant_family_freq, "Results/PatternFamilies/Quadrant_Family_Frequencies.csv", row.names = FALSE)



#DESCRIPTIONS
quadrant_family_descriptions <- quadrant_family_lookup %>%
  distinct(quad_family, exact_structure, letter_profile) %>%
  mutate(
    description = paste0(
      case_when(
        exact_structure == "CI-only" ~ "Central incisor only",
        exact_structure == "LI-only" ~ "Lateral incisor only",
        exact_structure == "C-only" ~ "Canine only",
        exact_structure == "CI+LI" ~ "Central and lateral incisors",
        exact_structure == "CI+C" ~ "Central incisor and canine",
        exact_structure == "LI+C" ~ "Lateral incisor and canine",
        exact_structure == "All-three" ~ "All three teeth",
        TRUE ~ exact_structure
      ),
      ", ",
      ifelse(
        is.na(letter_profile),
        "",
        paste0(
          ifelse(str_detect(letter_profile, "^mixed_"), "mixed ", ""),
          "modifications (", letter_profile, ")"
        )
      )
    )
  ) %>%
  select(quad_family, description) %>%
  arrange(quad_family)

write.csv(
  quadrant_family_descriptions,
  "Results/PatternFamilies/Quadrant_Family_Descriptions.csv",
  row.names = FALSE
)


#QUADRANT FAMILY FREQUENCIES
quadrant_family_freq <- quadrant_family_long %>%
  filter(!is.na(quad_family)) %>%
  
  count(quad_family, quadrant) %>%
  
  pivot_wider(
    names_from = quadrant,
    values_from = n,
    values_fill = 0
  ) %>%
  
  rename(
    right_max_n = max_right,
    left_max_n  = max_left,
    right_mand_n = mand_right,
    left_mand_n  = mand_left
  ) %>%
  
  mutate(
    total_n = right_max_n + left_max_n + right_mand_n + left_mand_n
  ) %>%
  
  arrange(desc(total_n)) %>%
  
  select(
    quad_family,
    right_max_n,
    left_max_n,
    right_mand_n,
    left_mand_n,
    total_n
  )


write.csv(
  quadrant_family_freq,
  "Results/PatternFamilies/Quadrant_Family_Frequencies.csv",
  row.names = FALSE
)
