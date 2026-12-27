library(ggplot2)

# 1. Import the dataset 
insurance <- read.csv("Dataset/insurance.csv")

# 2. Check the number of rows and columns
dim(insurance)

# 3. Check rows and columns separately
nrow(insurance)
ncol(insurance)

# 4. Display the column names
colnames(insurance)

# 5. Examine the structure and data types
str(insurance)

# 6. Display the first six records
head(insurance)

# Summary statistics for numerical attributes
numerical_data <- insurance[c("age", "bmi", "children", "charges")]

summary_stats <- data.frame(
  Mean = sapply(numerical_data, mean),
  Median = sapply(numerical_data, median),
  SD = sapply(numerical_data, sd),
  Minimum = sapply(numerical_data, min),
  Maximum = sapply(numerical_data, max)
)

round(summary_stats, 2)

# Figure a — Distribution of medical charges
ggplot(insurance, aes(x = charges)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  labs(
    title = "Distribution of Medical Insurance Charges",
    x = "Medical Charges",
    y = "Frequency"
  ) +
  theme_minimal()

# Figure b — Distribution of BMI

ggplot(insurance, aes(x = bmi)) +
  geom_histogram(bins = 30, fill = "orange", color = "white") +
  labs(
    title = "Distribution of BMI",
    x = "BMI",
    y = "Frequency"
  ) +
  theme_minimal()

# Figure c — Age vs Medical Charges

ggplot(insurance, aes(x = age, y = charges)) +
  geom_point(aes(color = smoker), alpha = 0.6) +
  labs(
    title = "Relationship Between Age and Medical Charges",
    x = "Age (years)",
    y = "Medical Charges",
    color = "Smoker"
  ) +
  theme_minimal()


# Frequency of categorical attributes
table(insurance$sex)
table(insurance$smoker)
table(insurance$region)



