# Identifying Patterns for central incisor - lateral incisor - canine
quadrant_dictionary <- quadrant_patterns %>%
  select(upper_left, upper_right, lower_left, lower_right) %>%
  pivot_longer(
    cols = everything(),
    names_to = "quadrant",
    values_to = "pattern"
  ) %>%
  distinct(pattern) %>%
  filter(!is.na(pattern)) %>%
  arrange(pattern) %>%
  mutate(
    pattern_id = paste0("QP_", str_pad(row_number(), width = 3, pad = "0"))
  ) %>%
  select(pattern_id, pattern)

write.csv(quadrant_dictionary, "Dictionary_Unique_Pattern.csv", row.names = FALSE)
