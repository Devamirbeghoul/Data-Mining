library(ggplot2)

# 1- Convert predictions back to the original charges scale

# Calculate the smearing factor using training residuals
smearing_factor <- mean(exp(residuals(linear_model)))

# Convert predicted log charges into predicted medical charges
predicted_charges <- exp(predictions) * smearing_factor

# Get actual medical charges from the testing dataset
actual_charges <- test_data$charges


# 2- Calculate evaluation metrics

# Mean Absolute Error (MAE)
MAE <- mean(abs(actual_charges - predicted_charges))

# Root Mean Squared Error (RMSE)
RMSE <- sqrt(mean((actual_charges - predicted_charges)^2))

# Coefficient of Determination (R-squared)
R_squared <- 1 - sum((actual_charges - predicted_charges)^2) /
  sum((actual_charges - mean(actual_charges))^2)

# Display the results
evaluation_results <- data.frame(
  Model = "Multiple Linear Regression",
  MAE = MAE,
  RMSE = RMSE,
  R_squared = R_squared
)

# Display the results with rounded numerical values
evaluation_results$MAE <- round(evaluation_results$MAE, 3)
evaluation_results$RMSE <- round(evaluation_results$RMSE, 3)
evaluation_results$R_squared <- round(evaluation_results$R_squared, 3)

evaluation_results


# 3- Compare actual and predicted medical charges

evaluation_data <- data.frame(
  Actual = actual_charges,
  Predicted = predicted_charges
)

head(evaluation_data)


# 4- Visualize actual vs predicted medical charges

ggplot(evaluation_data, aes(x = Actual, y = Predicted)) +
  geom_point(color = "steelblue", alpha = 0.6) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "Actual vs Predicted Medical Charges",
    x = "Actual Medical Charges",
    y = "Predicted Medical Charges"
  ) +
  theme_minimal()


# bonus


# 6.3 Impact of Preprocessing

# 1- Build a model without logarithmic transformation

linear_model_original <- lm(
  charges ~ age + sex + bmi + children + smoker + region,
  data = train_data
)

# 2- Generate predictions using the testing dataset

predictions_original <- predict(
  linear_model_original,
  newdata = test_data
)

# 3- Calculate evaluation metrics without log transformation

MAE_original <- mean(abs(
  actual_charges - predictions_original
))

RMSE_original <- sqrt(mean(
  (actual_charges - predictions_original)^2
))

R_squared_original <- 1 -
  sum((actual_charges - predictions_original)^2) /
  sum((actual_charges - mean(actual_charges))^2)


# 4- Compare both models

comparison_results <- data.frame(
  Model = c(
    "With Log Transformation",
    "Without Log Transformation"
  ),
  MAE = c(MAE, MAE_original),
  RMSE = c(RMSE, RMSE_original),
  R_squared = c(R_squared, R_squared_original)
)

# Round numerical results
comparison_results$MAE <- round(comparison_results$MAE, 3)
comparison_results$RMSE <- round(comparison_results$RMSE, 3)
comparison_results$R_squared <- round(
  comparison_results$R_squared, 3
)

comparison_results
