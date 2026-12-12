#Importing the dataset
BMI<-read.csv("/Users/Workspace/bmi.csv")
head(BMI, 5)
#N.of Rows and Columns
dim(BMI)
#N.of Observations
nrow(BMI)
#N.of Variables or features
ncol(BMI)
#examining column names
names(BMI)
str(BMI)
sapply(BMI, class)
#identifying data types of variable
data_types <- data.frame(
  Variable = names(BMI),
  R_Data_Type = sapply(BMI, function(x) class(x)[1]),
  Variable_Type = sapply(BMI, function(x) {
    if (is.numeric(x)) {
      "Numerical"
    } else {
      "Categorical"
    }
  })
)

print(data_types)


# Calculate summary statistics
summary_stats <- data.frame(
  Mean = sapply(numerical_data, mean),
  Median = sapply(numerical_data, median),
  Minimum = sapply(numerical_data, min),
  Maximum = sapply(numerical_data, max),
  Standard_Deviation = sapply(numerical_data, sd)
)

print(round(summary_stats, 2))

# Age distribution
hist(BMI$Age,
     main = "Distribution of Age",
     xlab = "Age",
     col = "lightblue")

# Height distribution
hist(BMI$Height,
     main = "Distribution of Height",
     xlab = "Height (m)",
     col = "lightgreen")

# Weight distribution
hist(BMI$Weight,
     main = "Distribution of Weight",
     xlab = "Weight (kg)",
     col = "lightpink")

# BMI distribution
hist(BMI$Bmi,
     main = "Distribution of BMI",
     xlab = "BMI",
     col = "lightyellow")

#
summary(BMI[, c("Age", "Height", "Weight", "Bmi")])
BMI[BMI$Age <= 0 | BMI$Height <= 0 |
      BMI$Weight <= 0 | BMI$Bmi <= 0, ]
sapply(numerical_data, min, na.rm = TRUE)
sapply(numerical_data, max, na.rm = TRUE)


check_outliers <- function(x, variable_name) {
  
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  
  IQR_value <- IQR(x, na.rm = TRUE)
  
  lower_limit <- Q1 - 1.5 * IQR_value
  upper_limit <- Q3 + 1.5 * IQR_value
  
  outliers <- x[
    !is.na(x) &
      (x < lower_limit | x > upper_limit)
  ]
  
  cat("\nVariable:", variable_name, "\n")
  cat("Lower limit:", lower_limit, "\n")
  cat("Upper limit:", upper_limit, "\n")
  cat("Number of potential outliers:", length(outliers), "\n")
  print(outliers)
}

check_outliers(BMI$Age, "Age")
check_outliers(BMI$Height, "Height")
check_outliers(BMI$Weight, "Weight")
check_outliers(BMI$Bmi, "BMI")


par(mfrow = c(2, 2))

boxplot(BMI$Age,
        main = "Age Boxplot",
        ylab = "Age",
        col = "lightblue")

boxplot(BMI$Height,
        main = "Height Boxplot",
        ylab = "Height (m)",
        col = "lightgreen")

boxplot(BMI$Weight,
        main = "Weight Boxplot",
        ylab = "Weight (kg)",
        col = "lightpink")

boxplot(BMI$Bmi,
        main = "BMI Boxplot",
        ylab = "BMI",
        col = "lightyellow")

par(mfrow = c(1, 1))


summary(numerical_data)

# Check potential outliers using IQR method
check_outliers <- function(x, variable_name) {
  
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  
  IQR_value <- IQR(x, na.rm = TRUE)
  
  lower_limit <- Q1 - 1.5 * IQR_value
  upper_limit <- Q3 + 1.5 * IQR_value
  
  outliers <- x[
    !is.na(x) &
      (x < lower_limit | x > upper_limit)
  ]
  
  cat("\nVariable:", variable_name, "\n")
  cat("Lower limit:", lower_limit, "\n")
  cat("Upper limit:", upper_limit, "\n")
  cat("Number of potential outliers:", length(outliers), "\n")
  print(outliers)
}

check_outliers(BMI$Age, "Age")
check_outliers(BMI$Height, "Height")
check_outliers(BMI$Weight, "Weight")
check_outliers(BMI$Bmi, "BMI")

# Boxplots to visualise potential outliers
par(mfrow = c(2, 2))

boxplot(BMI$Age,
        main = "Age Boxplot",
        ylab = "Age",
        col = "lightblue")

boxplot(BMI$Height,
        main = "Height Boxplot",
        ylab = "Height (m)",
        col = "lightgreen")

boxplot(BMI$Weight,
        main = "Weight Boxplot",
        ylab = "Weight (kg)",
        col = "lightpink")

boxplot(BMI$Bmi,
        main = "BMI Boxplot",
        ylab = "BMI",
        col = "lightyellow")

par(mfrow = c(1, 1))


#BMI classification variable understanding
if ("BmiClass" %in% names(BMI)) {
  
  # Check BMI classification data type
  class(BMI$BmiClass)
  
  # Display available categories
  unique(BMI$BmiClass)
  
  # Convert to factor if stored as character
  if (is.character(BMI$BmiClass)) {
    BMI$BmiClass <- as.factor(BMI$BmiClass)
  }
  
  # Count observations in each category
  print(table(BMI$BmiClass, useNA = "ifany"))
  
  # Calculate category percentages
  print(round(prop.table(table(BMI$BmiClass)) * 100, 2))
  
  # Visualise BMI classification
  barplot(table(BMI$BmiClass),
          main = "Distribution of BMI Classification",
          xlab = "BMI Classification",
          ylab = "Number of Observations",
          col = "lightblue")
  
} else {
  print("BMI classification variable is not present.")
}
