# Graphs and Visualisation Validation
# Heart Disease Analysis Project

# Step 1: Load the dataset

heart_data <- read.csv(file.choose())

dim(heart_data)
names(heart_data)

# Step 2: Set full chest pain labels

heart_data$ChestPainType <- factor(
  heart_data$ChestPainType,
  levels = c("ASY", "ATA", "NAP", "TA"),
  labels = c("Asymptomatic",
             "Atypical Angina",
             "Non-Anginal Pain",
             "Typical Angina")
)

heart_data$HeartDisease <- as.factor(
  heart_data$HeartDisease
)

# Step 3: Verify frequency table

count_table <- table(
  heart_data$ChestPainType,
  heart_data$HeartDisease
)

print(count_table)

rowSums(count_table)
colSums(count_table)
sum(count_table)

# Step 4: Verify percentage table

percentage_table <- prop.table(
  count_table, margin = 1
) * 100

print(round(percentage_table, 2))
print(rowSums(percentage_table))

# Step 5: Percentage bar chart

par(mar = c(5, 5, 4, 2))

bp <- barplot(
  t(percentage_table),
  beside = FALSE,
  names.arg = c("Asymptomatic",
                "Atypical\nAngina",
                "Non-Anginal\nPain",
                "Typical\nAngina"),
  col = c("skyblue", "tomato"),
  ylim = c(0, 125),
  main = "Heart Disease by Chest Pain Type",
  xlab = "Chest Pain Type",
  ylab = "Percentage of Patients",
  cex.names = 0.9,
  cex.axis = 1.1,
  cex.lab = 1.2,
  cex.main = 1.2,
  yaxt = "n"
)

axis(2, at = seq(0, 100, 20),
     las = 1, cex.axis = 1.1)

# Display percentage values inside bars

text(
  x = bp,
  y = percentage_table[, 1] / 2,
  labels = sprintf("%.2f%%",
                   percentage_table[, 1]),
  cex = 0.85,
  font = 2,
  col = "black"
)

text(
  x = bp,
  y = percentage_table[, 1] +
    percentage_table[, 2] / 2,
  labels = sprintf("%.2f%%",
                   percentage_table[, 2]),
  cex = 0.85,
  font = 2,
  col = "black"
)

legend(
  "top",
  legend = c("No Heart Disease",
             "Heart Disease"),
  fill = c("skyblue", "tomato"),
  horiz = TRUE,
  cex = 0.9,
  bty = "n"
)

# Step 6: Patient count bar chart

par(mar = c(5, 5, 4, 2))

bp_count <- barplot(
  t(count_table),
  beside = TRUE,
  names.arg = c("Asymptomatic",
                "Atypical\nAngina",
                "Non-Anginal\nPain",
                "Typical\nAngina"),
  col = c("skyblue", "tomato"),
  ylim = c(0, 500),
  main = "Patient Counts by Chest Pain Type",
  xlab = "Chest Pain Type",
  ylab = "Number of Patients",
  cex.names = 0.9,
  cex.axis = 1.1,
  cex.lab = 1.2,
  cex.main = 1.2,
  yaxt = "n",
  legend.text = FALSE
)

axis(2, at = seq(0, 400, 100),
     las = 1, cex.axis = 1.1)

# Display patient counts above bars

text(
  x = bp_count,
  y = t(count_table),
  labels = t(count_table),
  pos = 3,
  cex = 0.85,
  font = 2,
  col = "black"
)

legend(
  "top",
  legend = c("No Heart Disease",
             "Heart Disease"),
  fill = c("skyblue", "tomato"),
  horiz = TRUE,
  cex = 0.9,
  bty = "n"
)