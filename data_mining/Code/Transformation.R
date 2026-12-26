library(ggplot2)


# 1- Get ready

# Create a copy for the transformation stage
insurance_transformed <- insurance_clean


# 2- Categorical encoding

# Convert categorical attributes into factors
insurance_transformed$sex <- as.factor(insurance_transformed$sex)
insurance_transformed$smoker <- as.factor(insurance_transformed$smoker)
insurance_transformed$region <- as.factor(insurance_transformed$region)

# Check the new data types
str(insurance_transformed)

# Check the factor levels
levels(insurance_transformed$sex)
levels(insurance_transformed$smoker)
levels(insurance_transformed$region)


# 3- Logarithmic transformation

# Create a new column without modifying original charges
insurance_transformed$log_charges <- log(insurance_transformed$charges)

# Check the new column
summary(insurance_transformed$log_charges)

# Compare original and transformed values
head(insurance_transformed[c("charges", "log_charges")])


# 4- Visualize the transformation

# Original charges
p1 <- ggplot(insurance_transformed, aes(x = charges)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  labs(
    title = "Original Distribution of Charges",
    x = "Medical Charges",
    y = "Frequency"
  ) +
  theme_minimal()


# Log-transformed charges
p2 <- ggplot(insurance_transformed, aes(x = log_charges)) +
  geom_histogram(bins = 30, fill = "orange", color = "white") +
  labs(
    title = "Distribution of Log-Transformed Charges",
    x = "Log of Medical Charges",
    y = "Frequency"
  ) +
  theme_minimal()


# Display both figures
p1
p2


# 5- Final dataset verification

# Display the structure of the transformed dataset
str(insurance_transformed)

# Check the dimensions
dim(insurance_transformed)

# Check the new target variable
summary(insurance_transformed$log_charges)

# Check the first six records
head(insurance_transformed)
