
library(ggplot2)

# 1- Divide the dataset into training and testing sets

# Set a seed to obtain reproducible results
set.seed(123)

# Select 80% of observations for training
train_index <- sample(
  1:nrow(insurance_transformed),
  size = floor(0.8 * nrow(insurance_transformed))
)

# Create training and testing datasets
train_data <- insurance_transformed[train_index, ]
test_data <- insurance_transformed[-train_index, ]

# Check the dimensions
dim(train_data)
dim(test_data)


# 2- Build the Multiple Linear Regression model

# Train the model using the training dataset
linear_model <- lm(
  log_charges ~ age + sex + bmi + children + smoker + region,
  data = train_data
)

# Display the model results
summary(linear_model)


# 3- Generate predictions using the testing dataset

predictions <- predict(
  linear_model,
  newdata = test_data
)

# Compare actual and predicted log charges
results <- data.frame(
  Actual = test_data$log_charges,
  Predicted = predictions
)

# Display the first six predictions
head(results)


# 4- Visualize actual and predicted values

ggplot(results, aes(x = Actual, y = Predicted)) +
  geom_point(color = "steelblue", alpha = 0.6) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "Actual vs Predicted Log Medical Charges",
    x = "Actual Log Charges",
    y = "Predicted Log Charges"
  ) +
  theme_minimal()
