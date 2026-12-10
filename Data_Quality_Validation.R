# Data Quality and Preprocessing Validation
# Heart Disease Analysis Project

# Step 1: Load the dataset
heart_data <- read.csv(file.choose())

# Check dataset dimensions
dim(heart_data)

# Check column names
names(heart_data)

# Check data types
str(heart_data)

# Step 2: Check missing values
missing_values <- colSums(is.na(heart_data))
print(missing_values)

# Total missing values
sum(is.na(heart_data))

# Step 3: Check duplicate records
duplicate_count <- sum(duplicated(heart_data))
print(duplicate_count)

# Step 4: Check categorical values
unique(heart_data$Sex)
unique(heart_data$ChestPainType)
unique(heart_data$RestingECG)
unique(heart_data$ExerciseAngina)
unique(heart_data$ST_Slope)
unique(heart_data$HeartDisease)

# Step 5: Check numerical values
summary(heart_data[, c("Age", "RestingBP",
                       "Cholesterol", "MaxHR",
                       "Oldpeak")])

# Step 6: Identify unusual numerical values

# Check zero cholesterol values
sum(heart_data$Cholesterol == 0)

# Check zero resting blood pressure values
sum(heart_data$RestingBP == 0)

# Check negative Oldpeak values
sum(heart_data$Oldpeak < 0)

# Validate binary variables
all(heart_data$HeartDisease %in% c(0, 1))
all(heart_data$FastingBS %in% c(0, 1))

# Step 7: Data quality summary

quality_summary <- data.frame(
  Total_Records = nrow(heart_data),
  Total_Columns = ncol(heart_data),
  Missing_Values = sum(is.na(heart_data)),
  Duplicate_Records = sum(duplicated(heart_data)),
  Zero_Cholesterol = sum(heart_data$Cholesterol == 0),
  Zero_RestingBP = sum(heart_data$RestingBP == 0),
  Negative_Oldpeak = sum(heart_data$Oldpeak < 0)
)

print(quality_summary)

