library(tidyverse)

data_raw <- read.csv("data/insurance_costs.csv")

cat("Dimensions:", nrow(data_raw), "rows x", ncol(data_raw), "columns\n")
str(data_raw)
glimpse(data_raw)

cat("Missing values per column:\n")
colSums(is.na(data_raw))

cat("Total missing cells:", sum(is.na(data_raw)), "\n")

cat_cols <- c("sex", "region", "smoker", "chronic_condition", "exercise_level",
              "plan_type")

for (col in cat_cols) {
  cat(col, ":", sort(unique(data_raw[[col]])), "\n")
}