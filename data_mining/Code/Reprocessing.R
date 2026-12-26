
# Keep an unchanged copy of the original dataset
insurance_raw <- insurance

# Create the dataset that we will preprocess
insurance_clean <- insurance


# 1) Data quality problems and actions

# Data problems


# 1- Missing values

# Count missing values in each attribute
colSums(is.na(insurance_clean))

# Calculate the total number of missing values
sum(is.na(insurance_clean))


# 2- Duplicated values

# Count duplicated rows
sum(duplicated(insurance_clean))

# Display duplicated rows
insurance_clean[duplicated(insurance_clean), ]


# 3- Invalid or inconsistent values

# Check numerical attributes
summary(insurance_clean[c("age", "bmi", "children", "charges")])

# Check categorical attributes with details
table(insurance_clean$sex)
table(insurance_clean$smoker)
table(insurance_clean$region)

# Check categorical attributes
unique(insurance_clean$sex)
unique(insurance_clean$smoker)
unique(insurance_clean$region)


# 4- Check data types

# Display the structure of the dataset
str(insurance_clean)

# Check the class of each attribute
sapply(insurance_clean, class)


# Dataset problems solving (duplicate values only)

# Remove duplicated records, keeping the first occurrence
insurance_clean <- insurance_clean[!duplicated(insurance_clean), ]

# Check the new dataset dimensions
dim(insurance_clean)

# Check duplicated records again
sum(duplicated(insurance_clean))

# Check missing values again
sum(is.na(insurance_clean))


# Final dataset verification
dim(insurance_clean)
sum(duplicated(insurance_clean))
sum(is.na(insurance_clean))


# 2) Outliers

# I use Tukey's fences (IQR method)


# 1- Detection phase

# Select numerical attributes
numerical_data <- insurance_clean[
  c("age", "bmi", "children", "charges")
]

# Calculate outlier limits and counts
outlier_results <- lapply(numerical_data, function(x) {
  
  Q1 <- quantile(x, 0.25)
  Q3 <- quantile(x, 0.75)
  IQR_value <- IQR(x)
  
  lower <- Q1 - 1.5 * IQR_value
  upper <- Q3 + 1.5 * IQR_value
  
  outliers <- x[x < lower | x > upper]
  
  c(
    Lower_Limit = lower,
    Upper_Limit = upper,
    Outlier_Count = length(outliers)
  )
})

# Display results
round(as.data.frame(outlier_results), 2)


# 2- Display rows containing potential outliers

for (attribute in names(numerical_data)) {
  
  Q1 <- quantile(numerical_data[[attribute]], 0.25)
  Q3 <- quantile(numerical_data[[attribute]], 0.75)
  IQR_value <- IQR(numerical_data[[attribute]])
  
  lower <- Q1 - 1.5 * IQR_value
  upper <- Q3 + 1.5 * IQR_value
  
  cat("\nOutliers in:", attribute, "\n")
  
  print(
    insurance_clean[
      numerical_data[[attribute]] < lower |
        numerical_data[[attribute]] > upper,
    ]
  )
}


# 3- Visualize potential outliers

# Boxplots before outlier treatment
par(mfrow = c(2, 2))

boxplot(insurance_clean$age,
        main = "Age",
        col = "lightblue")

boxplot(insurance_clean$bmi,
        main = "BMI",
        col = "lightgreen")

boxplot(insurance_clean$children,
        main = "Children",
        col = "lightyellow")

boxplot(insurance_clean$charges,
        main = "Medical Charges",
        col = "lightpink")

par(mfrow = c(1, 1))


# 4- Inspect BMI and medical charges outliers

# Calculate BMI upper limit
bmi_upper <- quantile(insurance_clean$bmi, 0.75) +
  1.5 * IQR(insurance_clean$bmi)

# Calculate medical charges upper limit
charges_upper <- quantile(insurance_clean$charges, 0.75) +
  1.5 * IQR(insurance_clean$charges)

# Identify BMI outliers
bmi_outliers <- insurance_clean[
  insurance_clean$bmi > bmi_upper,
]

# Identify medical charge outliers
charges_outliers <- insurance_clean[
  insurance_clean$charges > charges_upper,
]

# Display BMI outliers
bmi_outliers

# Display medical charge outliers
charges_outliers

# Check smoking status among high-charge observations
table(charges_outliers$smoker)


# 5- Final decision

# Keep all potential outliers
# No capping, correction, or removal is applied
