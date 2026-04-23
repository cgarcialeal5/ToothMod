## Pattern Comparison
pattern_sym <- function(data1, data2){
  
  name1 <- sub("_s$", "", deparse(substitute(data1)))
  name2 <- sub("_s$", "", deparse(substitute(data2)))
  
  col1 <- paste0(name1, "_pattern")
  col2 <- paste0(name2, "_pattern")
    
  pair_table <- full_join(
    data1 %>% 
      select(ID, pattern),
    data2 %>%
      select(ID, pattern),
    by = "ID"
  )
  
  names(pair_table)[names(pair_table) == "pattern.x"] <- col1
  names(pair_table)[names(pair_table) == "pattern.y"] <- col2
  
  sym_table <- pair_table %>%
    filter(
      !is.na(.data[[col1]]), 
      !is.na(.data[[col2]]),
      .data[[col1]] == .data[[col2]]
      ) %>%
    mutate(
      pattern = .data[[col1]],
      comparison = paste(name1, "vs", name2)
    )
  
  pattern_counts <- sym_table %>%
    count(pattern, sort = TRUE)
  
  list(
    pairs = pair_table,
    symmetric = sym_table,
    pattern_counts = pattern_counts
  )
}

#UPPER AND LOWER QUADRANTS
## Generate analysis
uplo <- pattern_sym(
  data1 = up_s,
  data2 = lo_s
)

## Extract tables
uplo_c <- uplo$pairs
uplo_s <- uplo$symmetric
uplo_patterns <- uplo$pattern_counts

#LEFT AND RIGHT QUADRANTS
##Generate analysis
leri <- pattern_sym(
  data1 = le_s,
  data2 = ri_s
)
## Extract Table
leri_c <- leri$pairs
leri_s <- leri$symmetric
leri_patterns <- leri$pattern_counts

