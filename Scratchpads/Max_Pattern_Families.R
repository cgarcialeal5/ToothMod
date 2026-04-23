# BUILD FUNCTIONS
get_max_structure <- function(rc, rli, rci, lci, lli, lc) {
  present_ci <- any(!is.na(c(rci, lci)))
  present_li <- any(!is.na(c(rli, lli)))
  present_c  <- any(!is.na(c(rc, lc)))
  
  present <- c(present_ci, present_li, present_c)
  
  case_when(
    all(!present) ~ NA_character_,
    present_ci & !present_li & !present_c ~ "CI-only",
    !present_ci & present_li & !present_c ~ "LI-only",
    !present_ci & !present_li & present_c ~ "C-only",
    present_ci & present_li & !present_c ~ "CI+LI",
    present_ci & !present_li & present_c ~ "CI+C",
    !present_ci & present_li & present_c ~ "LI+C",
    present_ci & present_li & present_c ~ "All-three"
  )
}

get_max_letter_profile <- function(rc, rli, rci, lci, lli, lc) {
  vals <- c(rc, rli, rci, lci, lli, lc)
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

make_max_family <- function(rc, rli, rci, lci, lli, lc) {
  vals <- c(rc, rli, rci, lci, lli, lc)
  n_obs <- sum(!is.na(vals))
  
  structure <- get_max_structure(rc, rli, rci, lci, lli, lc)
  letter_profile <- get_max_letter_profile(rc, rli, rci, lci, lli, lc)
  
  if (is.na(structure)) {
    return(NA_character_)
  }
  
  if (n_obs == 5 && !is.na(letter_profile) && !str_detect(letter_profile, "^mixed_")) {
    return(paste0("All-six_", letter_profile))
  }
  
  if (n_obs == 6) {
    return(paste0("All-six_", letter_profile))
  }
  
  return(paste0(structure, "_", letter_profile))
}


# MAXILLARY TABLE WITH FAMILIES
maxillary_family_long <- maxillary_patterns %>%
  separate(
    max_pattern,
    into = c("rc_code", "rli_code", "rci_code", "lci_code", "lli_code", "lc_code"),
    sep = "-",
    remove = FALSE,
    fill = "right"
  ) %>%
  mutate(
    across(c(rc_code, rli_code, rci_code, lci_code, lli_code, lc_code), ~ na_if(., "NA"))
  ) %>%
  rowwise() %>%
  mutate(
    exact_structure = get_max_structure(rc_code, rli_code, rci_code, lci_code, lli_code, lc_code),
    letter_profile = get_max_letter_profile(rc_code, rli_code, rci_code, lci_code, lli_code, lc_code),
    max_family = make_max_family(rc_code, rli_code, rci_code, lci_code, lli_code, lc_code),
    one_na_grouped = case_when(
      sum(!is.na(c(rc_code, rli_code, rci_code, lci_code, lli_code, lc_code))) == 5 &
        !is.na(letter_profile) &
        !str_detect(letter_profile, "^mixed_") ~ TRUE,
      TRUE ~ FALSE
    )
  ) %>%
  ungroup()


# FAMILY LOOKUP TABLE
maxillary_family_lookup <- maxillary_family_long %>%
  distinct(
    max_pattern,
    exact_structure,
    letter_profile,
    max_family,
    one_na_grouped
  ) %>%
  filter(!is.na(max_pattern)) %>%
  arrange(max_family, max_pattern)

write.csv(
  maxillary_family_lookup,
  "Results/PatternFamilies/Maxillary_Family_Lookup.csv",
  row.names = FALSE
)

#FAMILY DESCRIPTIONS
maxillary_family_descriptions <- maxillary_family_lookup %>%
  distinct(max_family, exact_structure, letter_profile) %>%
  mutate(
    description = paste0(
      
      # STRUCTURE DESCRIPTION
      case_when(
        exact_structure == "CI-only" ~ "Central incisors only",
        exact_structure == "LI-only" ~ "Lateral incisors only",
        exact_structure == "C-only" ~ "Canines only",
        exact_structure == "CI+LI" ~ "Central and lateral incisors",
        exact_structure == "CI+C" ~ "Central incisors and canines",
        exact_structure == "LI+C" ~ "Lateral incisors and canines",
        exact_structure == "All-three" ~ "Central and lateral incisors and canines",
        TRUE ~ exact_structure
      ),
      
      # LETTER PROFILE DESCRIPTION
      ifelse(
        is.na(letter_profile),
        "",
        paste0(
          ", ",
          ifelse(str_detect(letter_profile, "^mixed_"), "mixed ", ""),
          "modifications (", letter_profile, ")"
        )
      )
    )
  ) %>%
  select(max_family, description) %>%
  arrange(max_family)

write.csv(maxillary_family_descriptions, "Results/PatternFamilies/Maxillary_Family_Descriptions.csv", row.names = FALSE)


# FAMILY FREQUENCIES
maxillary_family_freq <- maxillary_family_long %>%
  filter(!is.na(max_family)) %>%
  count(max_family) %>%
  rename(max_n = n) %>%
  arrange(desc(max_n))

write.csv(
  maxillary_family_freq,
  "Results/PatternFamilies/Maxillary_Family_Frequencies.csv",
  row.names = FALSE
)

