#MAXILLARY STATS 
##Clean data table
d_max_pattern <- maxillary_patterns %>%
  left_join(
    maxillary_family_lookup %>%
      select(max_pattern, max_family),
    by = "max_pattern"
  ) %>%
  mutate(
    sex = factor(sex),
    location = factor(location),
    time_period = factor(time_period)
  ) %>%
  filter(
    !is.na(max_family),
    !is.na(time_period),
    !is.na(location)
  )

## analysis
### Fisher
tab_max_time <- table(d_max_pattern$max_family, d_max_pattern$time_period)

max_fisher_time <- fisher.test(
  tab_max_time,
  simulate.p.value = TRUE,
  B = 10000
)

max_fisher_time

tab_max_location <- table(d_max_pattern$max_family, d_max_pattern$location)

max_fisher_location <- fisher.test(
  tab_max_location,
  simulate.p.value = TRUE,
  B = 10000
)

max_fisher_location

### Regressions
max_glm <- glm(
  I(max_family == "CI-only_B") ~ time_period + location,
  data = d_max_pattern,
  family = binomial
)

summary(max_glm)

max_time_glm <- glm(I(max_family == "CI-only_B") ~ time_period,
    data = d_max_pattern,
    family = binomial)
summary(max_time_glm)

max_location_glm <- glm(I(max_family == "CI-only_B") ~ location,
                        data = d_max_pattern,
                        family = binomial)
summary(max_location_glm)

## Saving all results
max_fisher_results <- data.frame(
  test = c("time", "location"),
  p_value = c(max_fisher_time$p.value, max_fisher_location$p.value)
)

write.csv(max_fisher_results,
          "Results/Maxillary/max_fisher_results.csv",
          row.names = FALSE)

write.csv(as.data.frame.matrix(tab_max_time),
          "Results/Maxillary/max_family_by_time.csv")

write.csv(as.data.frame.matrix(tab_max_location),
          "Results/Maxillary/max_family_by_location.csv")

extract_glm <- function(model, name) {
  s <- summary(model)
  
  data.frame(
    model = name,
    term = rownames(s$coefficients),
    estimate = s$coefficients[,1],
    std_error = s$coefficients[,2],
    z_value = s$coefficients[,3],
    p_value = s$coefficients[,4]
  )
}

glm_full <- extract_glm(max_glm, "time+location")
glm_time <- extract_glm(max_time_glm, "time_only")
glm_location <- extract_glm(max_location_glm, "location_only")

glm_all_results <- rbind(glm_full, glm_time, glm_location)

write.csv(glm_all_results,
          "Results/Maxillary/max_glm_results.csv",
          row.names = FALSE)

max_time_or <- exp(cbind(
  OR = coef(max_time_glm),
  confint(max_time_glm)
))

write.csv(max_time_or,
          "Results/Maxillary/max_time_odds_ratios.csv")


#MANDIBULAR ANALYSIS
## MANDIBULAR DATA
d_mand_pattern <- mandibular_patterns %>%
  left_join(
    mandibular_family_lookup %>%
      select(mand_pattern, mand_family),
    by = "mand_pattern"
  ) %>%
  mutate(
    sex = factor(sex),
    location = factor(location),
    time_period = factor(time_period)
  ) %>%
  filter(
    !is.na(mand_family),
    !is.na(time_period),
    !is.na(location)
  )

## Stats 
### Fisher
tab_mand_time <- table(d_mand_pattern$mand_family, d_mand_pattern$time_period)
tab_mand_location <- table(d_mand_pattern$mand_family, d_mand_pattern$location)

mand_fisher_time <- fisher.test(
  tab_mand_time,
  simulate.p.value = TRUE,
  B = 10000
)

mand_fisher_location <- fisher.test(
  tab_mand_location,
  simulate.p.value = TRUE,
  B = 10000
)

### Regressions
mand_glm <- glm(
  I(mand_family == "CI-only_B") ~ time_period + location,
  data = d_mand_pattern,
  family = binomial
)

mand_time_glm <- glm(
  I(mand_family == "CI-only_B") ~ time_period,
  data = d_mand_pattern,
  family = binomial
)

mand_location_glm <- glm(
  I(mand_family == "CI-only_B") ~ location,
  data = d_mand_pattern,
  family = binomial
)

##SAVE
mand_fisher_results <- data.frame(
  test = c("time", "location"),
  p_value = c(mand_fisher_time$p.value, mand_fisher_location$p.value)
)

write.csv(mand_fisher_results,
          "Results/Mandibular/mand_fisher_results.csv",
          row.names = FALSE)

write.csv(as.data.frame.matrix(tab_mand_time),
          "Results/Mandibular/mand_family_by_time.csv")

write.csv(as.data.frame.matrix(tab_mand_location),
          "Results/Mandibular/mand_family_by_location.csv")


extract_glm <- function(model, name) {
  s <- summary(model)
  
  data.frame(
    model = name,
    term = rownames(s$coefficients),
    estimate = s$coefficients[,1],
    std_error = s$coefficients[,2],
    z_value = s$coefficients[,3],
    p_value = s$coefficients[,4]
  )
}

mand_glm_full <- extract_glm(mand_glm, "time+location")
mand_glm_time <- extract_glm(mand_time_glm, "time_only")
mand_glm_location <- extract_glm(mand_location_glm, "location_only")

mand_glm_all <- rbind(mand_glm_full, mand_glm_time, mand_glm_location)

write.csv(mand_glm_all,
          "Results/Mandibular/mand_glm_results.csv",
          row.names = FALSE)

mand_time_or <- exp(cbind(
  OR = coef(mand_time_glm),
  confint(mand_time_glm)
))

write.csv(mand_time_or,
          "Results/Mandibular/mand_time_odds_ratios.csv")

