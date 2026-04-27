data_clean <- data_raw %>%
  
  # Fix inconsistencies
  mutate(
    across(c(sex, region, smoker, chronic_condition,
             exercise_level, plan_type), ~tolower(trimws(.x)))
  ) %>%
  
  # Impute missing BMI within region + sex group
  group_by(region, sex) %>%
  mutate(bmi = if_else(is.na(bmi), median(bmi, na.rm = TRUE), bmi)) %>%
  ungroup() %>%
  
  # Impute missing annual_checkups
  mutate(
    annual_checkups = if_else(
      is.na(annual_checkups),
      median(annual_checkups, na.rm = TRUE),
      annual_checkups
    )
  ) %>%
  
  # Convert to proper types
  mutate(
    sex               = factor(sex),
    region            = factor(region),
    smoker            = if_else(smoker == "yes", 1L, 0L),
    chronic_condition = if_else(chronic_condition == "yes", 1L, 0L),
    exercise_level    = factor(exercise_level,
                               levels = c("low", "medium", "high"),
                               ordered = TRUE),
    plan_type         = factor(plan_type,
                               levels = c("basic", "standard", "premium"),
                               ordered = TRUE)
  ) %>%
  
  # New variables
  mutate(
    bmi_category = cut(
      bmi,
      breaks = c(-Inf, 18.5, 25, 30, Inf),
      labels = c("underweight", "normal", "overweight", "obese"),
      right  = FALSE
    ),
    age_group = cut(
      age,
      breaks = c(-Inf, 34, 42, 51, Inf),
      labels = c("18-34", "35-42", "43-51", "52+"),
      right  = TRUE
    ),
    smoker_obese    = if_else(smoker == 1L & bmi_category == "obese", 1L, 0L)
  )

get_mode <- function(x) {
  x <- x[!is.na(x)]
  names(sort(table(x), decreasing = TRUE))[1]
}

data_clean <- data_clean %>%
  group_by(sex, age_group) %>%
  mutate(
    exercise_level = factor(
      if_else(is.na(exercise_level),
             get_mode(exercise_level),
             as.character(exercise_level)),
      levels = c("low", "medium", "high"),
      ordered = TRUE
    )
  ) %>%
  ungroup()

# Clean results
glimpse(data_clean)
cat("Missing values:\n")
colSums(is.na(data_clean))
cat("Exercise:", levels(data_clean$exercise_level), "\n")
cat("Plan type:", levels(data_clean$plan_type), "\n")
cat("BMI category:", levels(data_clean$bmi_category), "\n")
quantile(data_clean$age, probs = c(0, 0.25, 0.5, 0.75, 1))