heart <- read.csv(file.choose())
# 1. check dataset
dim(heart)
names(heart)
str(heart)

# 2. check missing values
colSums(is.na(heart))

# 3. Create frequency table
heart$ChestPainType <- as.factor(heart$ChestPainType)
heart$HeartDisease <- as.factor(heart$HeartDisease)
 disease_table <- table(heart$ChestPainType, heart$HeartDisease)
print(disease_table) 

# 4. Calculate percentages 
disease_percent <- prop.table(disease_table, margin = 1) * 100
print(round(disease_percent, 2))

# 5. Graph 1: Heart disease proportions
barplot(
  t(disease_percent),
  beside = FALSE,
  col = c("skyblue", "tomato"),
  ylim = c(0, 100), 
  main = "Heart Disease by Chest Pain Type",
  xlab = "Chest Pain Type",
  ylab = "Percentage of Patients",
  legend.text = c("No Heart Disease", "Heart Disease"),
  args.legend = list(x = "topright", cex = 0.7)
  )

# 6. Graph 2: Number of patients
barplot(
  t(disease_table),
  beside = TRUE,
  col = c("skyblue", "tomato"),
  main = "Patient Counts by Chest Pain Type",
  xlab = "Chest Pain Type",
  ylab = "Number of Patients",
  legend.text = c("No Heart Disease", "Heart Disease"),
  args.legend = list(x = "topright", cex = 0.7)
)

#c7. Chi-square statistical test
chi_result <- chisq.test(disease_table)
print(chi_result)

# 8. Check expected frequencies 
print(chi_result$expected)

# 9. Standardised residuals
print(round(chi_result$stdres, 2))

# 10. Check the association strength
n <- sum(disease_table)
cramers_v <- sqrt(
  as.numeric(chi_result$statistic) / 
  (n * min(nrow(disease_table) - 1,
           ncol(disease_table - 1)))
)
print(cramers_v)

# 11. Save statistical results
write.csv(
  as.data.frame.matrix(disease_table),
  "heart_disease_frequency_table.csv"
)
write.csv(
  as.data.frame.matrix(disease_percent),
  "heart_disease_percentage_table.csv"
)

png("Heart_Disease_percentage_Plot.png",
    width = 1200, height = 900)
barplot(
  t(disease_percent),
  beside = FALSE,
  col = c("skyblue", "tomato"),
  ylim = c(0, 100), 
  main = "Heart Disease by Chest Pain Type",
  xlab = "Chest Pain Type",
  ylab = "Percentage of Patients",
  legend.text = c("No Heart Disease", "Heart Disease"),
  args.legend = list(x = "topright", cex = 0.7)
)
dev.off()

png("Heart_Disease_Count_Plot.png",
    width = 1200, height = 900)
barplot(
  t(disease_table),
  beside = TRUE,
  col = c("skyblue", "tomato"),
  main = "Patient Counts by Chest Pain Type",
  xlab = "Chest Pain Type",
  ylab = "Number of Patients",
  legend.text = c("No Heart Disease", "Heart Disease"),
  args.legend = list(x = "topright", cex = 0.7)
)
dev.off()
