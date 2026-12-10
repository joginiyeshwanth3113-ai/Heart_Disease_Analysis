# Statistical Analysis and Validation
# Heart Disease Analysis Project

# Step 1: Load the dataset
heart <- read.csv(file.choose())

# Check dataset dimensions
dim(heart)

# Check column names
names(heart)
# Step 2: Create and validate frequency table
validation_table <- table(heart$ChestPainType,
                          heart$HeartDisease)

print(validation_table)

# Verify total observations
sum(validation_table)

# Check missing values in selected variables
sum(is.na(heart$ChestPainType))
sum(is.na(heart$HeartDisease))
# Step 3: Validate Chi-square test
validation_chi <- chisq.test(validation_table)

print(validation_chi)

# Check expected frequencies
print(round(validation_chi$expected, 2))

# Check minimum expected frequency
min(validation_chi$expected)

# Verify expected frequency assumption
all(validation_chi$expected >= 5)
# Step 4: Validate Cramer's V
n_validation <- sum(validation_table)

validation_cramers_v <- sqrt(
  as.numeric(validation_chi$statistic) /
    (n_validation * min(nrow(validation_table) - 1,
                        ncol(validation_table) - 1))
)

print(validation_cramers_v)

# Verify Chi-square results
print(validation_chi)

# Step 5: Validate hypothesis testing
alpha <- 0.05

if (validation_chi$p.value < alpha) {
  print("Reject the null hypothesis")
} else {
  print("Fail to reject the null hypothesis")
}

# Display association strength
print(round(validation_cramers_v, 4))