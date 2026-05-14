# =========================================================
# USED CAR PRICE ANALYSIS IN R
# Exploratory Statistical Analysis and Regression Modelling
# =========================================================

# ---------------------------------------------------------
# 1. Install and load required packages
# ---------------------------------------------------------
# Packages used for:
# - data manipulation
# - descriptive statistics
# - visualisation
# - contingency tables
# - correlation analysis
# - regression analysis

library(ggplot2)
library(tidyverse)
library(summarytools)
library(readxl)
library(gmodels)
library(Hmisc)

# ---------------------------------------------------------
# 2. Import datasets
# ---------------------------------------------------------
# Individual datasets are created for each car model.

AudiQ5 <- read.csv(file.choose())
AudiQ5

KiaSportage <- read.csv(file.choose())
KiaSportage

HyundaiTucson <- read.csv(file.choose())
HyundaiTucson

# ---------------------------------------------------------
# 3. Descriptive statistics for interval/ratio variables
# ---------------------------------------------------------
# Calculate:
# - minimum
# - maximum
# - standard deviation
# - mean
# - median
#
# Variables analysed:
# - price
# - mileage

descr(AudiQ5$price)
descr(AudiQ5$mileage)

descr(KiaSportage$price)
descr(KiaSportage$mileage)

descr(HyundaiTucson$price)
descr(HyundaiTucson$mileage)

# ---------------------------------------------------------
# 4. Frequency analysis for categorical variables
# ---------------------------------------------------------
# Frequency tables are generated for:
# - year
# - owners
# - colour
# - transmission
#
# The output includes:
# - frequency counts
# - proportions
# - cumulative percentages

freq(AudiQ5$year)
freq(AudiQ5$owners)
freq(AudiQ5$colour)
freq(AudiQ5$transmission)

freq(HyundaiTucson$year)
freq(HyundaiTucson$owners)
freq(HyundaiTucson$colour)
freq(HyundaiTucson$transmission)

freq(KiaSportage$year)
freq(KiaSportage$owners)
freq(KiaSportage$colour)
freq(KiaSportage$transmission)

# ---------------------------------------------------------
# 5. Data visualisation
# ---------------------------------------------------------
# Visualisations created:
# - histograms of car prices
# - boxplots of mileage
# - barplots of transmission type

# ---------------------------------------------------------
# Price histograms
# ---------------------------------------------------------

hist(
  AudiQ5$price,
  xlab = "Audi Q5",
  ylab = "Price Frequency",
  main = "Price Histogram of Audi Q5",
  border = "black",
  col = "pink"
)

hist(
  HyundaiTucson$price,
  xlab = "Hyundai Tucson",
  ylab = "Price Frequency",
  main = "Price Histogram of Hyundai Tucson",
  border = "black",
  col = "purple"
)

hist(
  KiaSportage$price,
  xlab = "Kia Sportage",
  ylab = "Price Frequency",
  main = "Price Histogram of Kia Sportage",
  border = "black",
  col = "lightblue"
)

# ---------------------------------------------------------
# Mileage boxplots
# ---------------------------------------------------------

boxplot(
  AudiQ5$mileage,
  xlab = "Audi Q5",
  ylab = "Mileage",
  main = "Audi Q5 Mileage",
  border = "black",
  col = "pink"
)

boxplot(
  HyundaiTucson$mileage,
  xlab = "Hyundai Tucson",
  ylab = "Mileage",
  main = "Hyundai Tucson Mileage",
  border = "black",
  col = "purple"
)

boxplot(
  KiaSportage$mileage,
  xlab = "Kia Sportage",
  ylab = "Mileage",
  main = "Kia Sportage Mileage",
  border = "black",
  col = "lightblue"
)

# ---------------------------------------------------------
# Transmission barplots
# ---------------------------------------------------------

Audi_Bar <- table(AudiQ5$transmission)
barplot(Audi_Bar)

Hyundai_Bar <- table(HyundaiTucson$transmission)
barplot(Hyundai_Bar)

Kia_Bar <- table(KiaSportage$transmission)
barplot(Kia_Bar)

# ---------------------------------------------------------
# 6. Hypothesis testing: comparison of mean prices
# ---------------------------------------------------------
# Independent two-sample t-test:
#
# Null hypothesis (H0):
# Mean prices are equal.
#
# Alternative hypothesis (H1):
# Mean prices differ significantly.

teststat <- t.test(
  AudiQ5$price,
  KiaSportage$price,
  alternative = "two.sided",
  mu = 0,
  paired = FALSE,
  var.equal = FALSE,
  conf.level = 0.95
)

teststat

# ---------------------------------------------------------
# 7. Quantile analysis of mileage
# ---------------------------------------------------------
# Calculate:
# - 1st quartile
# - median (2nd quartile)
# - 3rd quartile

quantile_Audi <- quantile(
  AudiQ5$mileage,
  c(0.25, 0.5, 0.75)
)

quantile_Hyundai <- quantile(
  HyundaiTucson$mileage,
  c(0.25, 0.5, 0.75)
)

quantile_Kia <- quantile(
  KiaSportage$mileage,
  c(0.25, 0.5, 0.75)
)

# ---------------------------------------------------------
# Create summary quantile table
# ---------------------------------------------------------

mytable <- matrix(
  c(
    quantile_Audi,
    quantile_Hyundai,
    quantile_Kia
  ),
  byrow = FALSE,
  ncol = 3
)

colnames(mytable) <- c(
  "Audi Q5",
  "Hyundai Tucson",
  "Kia Sportage"
)

rownames(mytable) <- c(
  "1st Quantile",
  "2nd Quantile",
  "3rd Quantile"
)

mytable

# ---------------------------------------------------------
# 8. Contingency table analysis
# ---------------------------------------------------------
# Cross-tabulation of categorical variables.

Table_Excel_Q <- read_excel(file.choose())

cross_table_cars <- CrossTable(
  as.matrix(Table_Excel_Q)
)

rownames(Table_Excel_Q) <- c(
  "1st Quantile",
  "2nd Quantile",
  "3rd Quantile"
)

# ---------------------------------------------------------
# 9. Chi-square test of independence
# ---------------------------------------------------------
# Tests whether mileage categories
# differ significantly across car types.

cross_table_excel <- read_excel(file.choose())

chisq.test(
  cross_table_excel[,2:4],
  correct = FALSE
)

# ---------------------------------------------------------
# 10. Correlation analysis
# ---------------------------------------------------------
# Correlation between:
# - price
# - mileage
#
# Additional correlation matrix generated
# for all selected variables.

cars_data <- read_excel(file.choose())

correlation <- cor(
  cars_data$price,
  cars_data$mileage
)

correlation

round(correlation, 3)

# ---------------------------------------------------------
# Select variables for correlation matrix
# ---------------------------------------------------------

cars_data1 <- cars_data %>%
  select(
    brand_number,
    mileage,
    price,
    year,
    owners,
    colour_number,
    transmission_number
  )

# Correlation matrix
cor(cars_data1)

# Correlation coefficients with significance
corr <- rcorr(as.matrix(cars_data1))

# ---------------------------------------------------------
# 11. Regression analysis
# ---------------------------------------------------------
# Dummy variables are created for:
# - car brands
# - colour
# - transmission type

cars_data$Audi <- ifelse(
  cars_data$brand_number == 1,
  1,
  0
)

cars_data$Hyundai <- ifelse(
  cars_data$brand_number == 2,
  1,
  0
)

cars_data$Kia <- ifelse(
  cars_data$brand_number == 3,
  1,
  0
)

cars_data$colour <- ifelse(
  cars_data$colour_number == 1,
  1,
  0
)

cars_data$transmission <- ifelse(
  cars_data$transmission_number == 1,
  1,
  0
)

# ---------------------------------------------------------
# Multiple linear regression model
# ---------------------------------------------------------
# Dependent variable:
# - price
#
# Independent variables:
# - year
# - colour
# - transmission
# - owners
# - Audi dummy
# - Kia dummy

regression_result <- lm(
  price ~ year +
    colour +
    transmission +
    owners +
    Audi +
    Kia,
  data = cars_data
)

# Regression output
summary(regression_result)

# =========================================================
# END OF ANALYSIS
# =========================================================