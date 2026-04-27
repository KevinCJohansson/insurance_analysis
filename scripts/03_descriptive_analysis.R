# Overall summary
summary(data_clean$charges)

data_clean %>%
  summarise(
    mean   = mean(charges),
    median = median(charges),
    sd     = sd(charges),
    min    = min(charges),
    max    = max(charges),
    q25    = quantile(charges, 0.25),
    q75    = quantile(charges, 0.75)
  )

# Table mean & median charges by group
group_vars <- c("smoker", "chronic_condition", "sex",
                "region", "bmi_category", "age_group",
                "exercise_level", "plan_type")

for (var in group_vars) {
  cat("\n", var, "\n")
  data_clean %>%
    group_by(.data[[var]]) %>%
    summarise(
      n      = n(),
      mean   = round(mean(charges), 2),
      median = round(median(charges), 2),
      sd     = round(sd(charges), 2)
    ) %>%
    print()
}

p_distribution <- ggplot(data_clean, aes(x = charges)) +
  geom_histogram(bins = 50, fill = "steelblue", color = "white", alpha = 0.8) +
  labs(
    title = "Distribution of insurance charges",
    x = "Charges",
    y = "Count"
  )

p_charges_by_bmi <- ggplot(data_clean, aes(x = bmi_category, y = charges, fill = bmi_category)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.4) +
  labs(
    title = "Insurance Charges by BMI Category",
    x = "BMI Category",
    y = "Charges"
  )

p_charges_by_age <-ggplot(data_clean, aes(x = age_group, y = charges, fill = age_group)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.4) +
  labs(
    title = "Insurance charges by age groups",
    x = "Age groups",
    y = "Charges"
  )

p_age_vs_charges_by_smoke_status <- data_clean %>%
  mutate(smoker = factor(smoker, labels = c("Non-smoker", "Smoker"))) %>%
  ggplot(aes(x = age, y = charges, color = smoker)) +
  geom_point(alpha = 0.4, size = 1.5) +
  geom_smooth(method = "lm", se = TRUE) +
  scale_color_manual(values = c("steelblue", "tomato")) +
  labs(
    title = "Age vs Insurance charges by smoker status",
    x = "Age",
    y = "Charges",
    color = NULL
  )

# Charges by smoker and chronic condition
p_charges_by_smoker_status_and_chronic_condition <- data_clean %>%
  mutate(
    smoker            = factor(smoker, labels = c("Non-smoker", "Smoker")),
    chronic_condition = factor(chronic_condition, labels = c("No", "Yes"))
  ) %>%
  ggplot(aes(x = chronic_condition, y = charges, fill = chronic_condition)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
  scale_fill_manual(values = c("steelblue", "tomato")) +
  facet_wrap(~smoker) +
  labs(
    title = "Charges by smoker status and chronic condition",
    x     = "Chronic Condition",
    y     = "Charges"
  )

# Correlation with charges
p_correlation <- data_clean %>%
  select(age, bmi, children, smoker, chronic_condition,
         prior_accidents, prior_claims, annual_checkups, charges) %>%
  cor(use = "complete.obs") %>%
  as.data.frame() %>%
  rownames_to_column("variable") %>%
  select(variable, correlation = charges) %>%
  filter(variable != "charges") %>%
  arrange(correlation) %>%
  mutate(
    variable  = factor(variable, levels = variable),
    direction = if_else(correlation >= 0, "positive", "negative")
  ) %>%
  ggplot(aes(x = variable, y = correlation, fill = direction)) +
  geom_col(alpha = 0.85) +
  geom_text(aes(label = round(correlation, 2),
            hjust = if_else(correlation >= 0, -0.2, 1.2)),
            size  = 3.5) +
  scale_fill_manual(values = c("steelblue", "tomato")) +
  scale_y_continuous(limits = c(-0.2, 0.8)) +
  coord_flip() +
  labs(
    title = "Correlation with insurance charges",
    x     = NULL,
    y     = "Correlation coefficient"
  )

ggsave("images/01_distribution_charges.png", p_distribution, width = 12, height = 6)
ggsave("images/02_charges_by_bmi.png", p_charges_by_bmi, width = 12, height = 6)
ggsave("images/03_charges_by_age.png", p_charges_by_age, width = 12, height = 6)
ggsave("images/04_age_vs_charges_by_smoke_status.png", p_age_vs_charges_by_smoke_status, width = 12, height = 6)
ggsave("images/05_charges_by_smoker_status_and_chronic_condition.png", p_charges_by_smoker_status_and_chronic_condition, width = 12, height = 6)
ggsave("images/06_correlation.png", p_correlation, width = 12, height = 6)
