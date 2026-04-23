# BUILD FUNCTIONS
get_mand_structure <- function(rc, rli, rci, lci, lli, lc) {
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

get_mand_letter_profile <- function(rc, rli, rci, lci, lli, lc) {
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

make_mand_family <- function(rc, rli, rci, lci, lli, lc) {
  vals <- c(rc, rli, rci, lci, lli, lc)
  n_obs <- sum(!is.na(vals))
  
  structure <- get_mand_structure(rc, rli, rci, lci, lli, lc)
  letter_profile <- get_mand_letter_profile(rc, rli, rci, lci, lli, lc)
  
  if (is.na(structure)) return(NA_character_)
  
  if (n_obs == 5 && !is.na(letter_profile) && !str_detect(letter_profile, "^mixed_")) {
    return(paste0("All-six_", letter_profile))
  }
  
  if (n_obs == 6) {
    return(paste0("All-six_", letter_profile))
  }
  
  return(paste0(structure, "_", letter_profile))
}


# MANDIBULAR TABLE WITH FAMILIES
mandibular_family_long <- mandibular_patterns %>%
  separate(
    mand_pattern,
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
    exact_structure = get_mand_structure(rc_code, rli_code, rci_code, lci_code, lli_code, lc_code),
    letter_profile = get_mand_letter_profile(rc_code, rli_code, rci_code, lci_code, lli_code, lc_code),
    mand_family = make_mand_family(rc_code, rli_code, rci_code, lci_code, lli_code, lc_code),
    one_na_grouped = case_when(
      sum(!is.na(c(rc_code, rli_code, rci_code, lci_code, lli_code, lc_code))) == 5 &
        !is.na(letter_profile) &
        !str_detect(letter_profile, "^mixed_") ~ TRUE,
      TRUE ~ FALSE
    )
  ) %>%
  ungroup()


# LOOKUP TABLE
mandibular_family_lookup <- mandibular_family_long %>%
  distinct(
    mand_pattern,
    exact_structure,
    letter_profile,
    mand_family,
    one_na_grouped
  ) %>%
  filter(!is.na(mand_pattern)) %>%
  arrange(mand_family, mand_pattern)

write.csv(mandibular_family_lookup, "Results/PatternFamilies/Mandibular_Family_Lookup.csv", row.names = FALSE)


# FREQUENCY TABLE
mandibular_family_freq <- mandibular_family_long %>%
  filter(!is.na(mand_family)) %>%
  count(mand_family) %>%
  rename(mand_n = n) %>%
  arrange(desc(mand_n))

write.csv(mandibular_family_freq, "Results/PatternFamilies/Mandibular_Family_Frequencies.csv", row.names = FALSE)


#MANDIBULAR DESCRIPTIONS
mandibular_family_descriptions <- mandibular_family_lookup %>%
  distinct(mand_family, exact_structure, letter_profile) %>%
  mutate(
    description = paste0(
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
  select(mand_family, description) %>%
  arrange(mand_family)

write.csv(mandibular_family_descriptions, "Results/PatternFamilies/Mandibular_Family_Descriptions.csv", row.names = FALSE)
