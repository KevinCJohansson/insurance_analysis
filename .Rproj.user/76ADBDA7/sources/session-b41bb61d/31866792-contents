model_1 <- lm(
  charges ~ age + smoker + chronic_condition,
  data = data_clean
  )

summary(model_1)

model_2 <- lm(
  charges ~ age + smoker + chronic_condition + bmi + 
  factor(exercise_level, ordered = FALSE),
  data = data_clean
)

summary(model_2)

model_3 <- lm(
  charges ~ age + smoker + chronic_condition + bmi + 
  factor(exercise_level, ordered = FALSE) + prior_accidents + prior_claims,
  data = data_clean
)

summary(model_3)

model_comparison <-tibble(
  model = c(
    "Model 1: age + smoker + chronical_condition",
    "Model 2: + bmi + exercise_level",
    "Model 3: + prior_accidents + prior_claims"
  ),
  r_squared = c(
    summary(model_1)$r.squared,
    summary(model_2)$r.squared,
    summary(model_3)$r.squared
  ),
  adjusted_r_squared = c(
    summary(model_1)$adj.r.squared,
    summary(model_2)$adj.r.squared,
    summary(model_3)$adj.r.squared
  ),
  residual_se = c(
    summary(model_1)$sigma,
    summary(model_2)$sigma,
    summary(model_3)$sigma
  )
)

model_comparison

model_1_diagnostics <- data_clean %>%
  mutate(
    fitted_value = fitted(model_1),
    residual = resid(model_1),
    model = "Model 1"
  )

model_2_diagnostics <- data_clean %>%
  mutate(
    fitted_value = fitted(model_2),
    residual = resid(model_2),
    model = "Model 2"
  )

model_3_diagnostics <- data_clean %>%
  mutate(
    fitted_value = fitted(model_3),
    residual = resid(model_3),
    model = "Model 3"
  )

model_3_diagnostics %>%
  select(charges, fitted_value, residual) %>%
  slice_head(n = 10)

p_residual_vs_predicted_value <- ggplot(model_3_diagnostics, aes(x = fitted_value, y = residual)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Residuals vs predicted value",
    x = "Insurance charge",
    y = "Residual"
  )

p_real_vs_predicted_price <- ggplot(model_3_diagnostics, aes(x = fitted_value, y = charges))+
  geom_point(alpha = 0.5) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") + 
  labs (
    title = "Real price vs predicted price",
    x = "Predicted price",
    y = "Real price"
  )

p_residuals_per_model <- bind_rows(model_1_diagnostics, model_2_diagnostics, model_3_diagnostics) %>%
  ggplot(aes(x = fitted_value, y = residual)) + 
  geom_point(alpha = 0.4) + 
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") + 
  facet_wrap(~model) + 
  labs(
    title = "Residuals from simple to more advanced models",
    x = "Predicted price",
    y = "residual"
  )

ggsave("images/07_residuals_vs_predicted_value.png", p_residual_vs_predicted_value, width = 12, height = 6)
ggsave("images/08_real_vs_predicted_price.png", p_real_vs_predicted_price, width = 12, height = 6)
ggsave("images/09_residuals_per_model.png", p_residuals_per_model, width = 12, height = 6)
