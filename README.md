# Heart Disease Analysis

## Project Overview
This project investigates the association between
chest pain type and heart disease using R.
The dataset contains 918 records and 12 variables.

## Methodology
- Data quality validation
- Frequency and percentage analysis
- Data visualisation
- Pearson's Chi-square test
- Cramer's V analysis

## Software Requirements
- R
- RStudio
- png package
- grid package

## Instructions to Run
1. Download and extract the repository.
2. Open Heart_Disease_Analysis.R in RStudio.
3. Set the working directory to the source file location.
4. Create the ~/R/library directory.
5. Install the png package in ~/R/library.
6. Run the complete R script.

## Statistical Results
- Total patients: 918
- Heart disease: 508
- No heart disease: 410
- Chi-square: 268.07
- Degrees of freedom: 3
- p-value: < 2.2e-16
- Cramer's V: 0.5403816

## Reproducibility Testing
Tharun tested the original R script using
R 4.6.2 and RStudio on a separate Windows computer.
Both graphs were reproduced successfully.
The PDF was opened and the statistical results
matched the original analysis.

## Conclusion
There is a statistically significant association
between chest pain type and heart disease.
