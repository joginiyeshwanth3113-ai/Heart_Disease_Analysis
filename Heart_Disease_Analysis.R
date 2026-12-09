heart <- read.csv("heart disease.csv")
# 1. check dataset
dim(heart)
names(heart)
str(heart)

# 2. check missing values
colSums(is.na(heart))

# 3. Create frequency table
heart$ChestPainType <- factor(
  heart$ChestPainType,
  levels = c("ASY", "ATA", "NAP", "TA"),
  labels = c(
    "Asymptomatic",
    "Atypical Angina",
    "Non-Anginal Pain",
    "Typical Angina"
  )
)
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
  names.arg = c("Asymptomatic",
              "Atypical\nAngina",
              "Non-Anginal\nPain",
              "Typical\nAngina"),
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
  names.arg = c("Asymptomatic",
              "Atypical\nAngina",
              "Non-Anginal\nPain",
              "Typical\nAngina"),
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
frequency_table <- as.data.frame.matrix(disease_table)

colnames(frequency_table) <- c("No Heart Disease (0)", "Heart Disease (1)")

frequency_table <- cbind(
  "Chest Pain Type" = rownames(frequency_table),
  frequency_table
)

write.csv(frequency_table,
          "heart_disease_frequency_table.csv",
          row.names = FALSE)


percentage_table <- as.data.frame.matrix(disease_percent)

colnames(percentage_table) <- c("No Heart Disease (0)", "Heart Disease (1)")

percentage_table <- cbind(
  "Chest Pain Type" = rownames(percentage_table),
  percentage_table
)

write.csv(percentage_table,
          "heart_disease_percentage_table.csv",
          row.names = FALSE)

# Save percentage graph
png("Heart_Disease_percentage_Plot.png",
    width = 1800, height = 1350,
    res = 300, pointsize = 12)

par(mar = c(5, 5, 4, 2))

bp <-barplot(
  t(disease_percent),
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
  y = disease_percent[, 1] / 2,
  labels = sprintf("%.2f%%", disease_percent[, 1]),
  cex = 0.85,
  font = 2,
  col = "black"
)

text(
  x = bp,
  y = disease_percent[, 1] + disease_percent[, 2] / 2,
  labels = sprintf("%.2f%%", disease_percent[, 2]),
  cex = 0.85,
  font = 2,
  col = "black"
)
legend(
  "top",
  legend = c("No Heart Disease", "Heart Disease"),
  fill = c("skyblue", "tomato"),
  horiz = TRUE,
  cex = 0.9,
  bty = "n"
)

dev.off()

# Save patient count graph
png("Heart_Disease_Count_Plot.png",
    width = 1800, height = 1350,
    res = 300, pointsize = 12)

par(mar = c(5, 5, 4, 2))

bp_count <-barplot(
  t(disease_table),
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
  y = t(disease_table),
  labels = t(disease_table),
  pos = 3,
  cex = 0.85,
  font = 2,
  col = "black"
)

legend(
  "top",
  legend = c("No Heart Disease", "Heart Disease"),
  fill = c("skyblue", "tomato"),
  horiz = TRUE,
  cex = 0.9,
  bty = "n"
)

dev.off()
# Save updated graphs into a single PDF
graphics.off()

library(png, lib.loc = "~/R/library")
library(grid)

pdf("Rplots.pdf", width = 8, height = 6)

grid.newpage()
grid.raster(
  readPNG("Heart_Disease_percentage_Plot.png")
)

grid.newpage()
grid.raster(
  readPNG("Heart_Disease_Count_Plot.png")
)

dev.off()