#importing the dataset
#the workspace is changed according to user system path
BMI<-read.csv("/Users/Workspace/bmi.csv")
# Checking dataset size, variable names and data types
dim(BMI)
names(BMI)
str(BMI)
# Identifying missing values using is.na()
missing_values <- is.na(BMI)
# Count missing values in each column
missing_count <- colSums(missing_values)
print(missing_count)
# Identifying duplicated rows
duplicate_rows <- duplicated(BMI)
print(duplicate_count)
# Count duplicate observations
duplicate_count <- sum(duplicate_rows)
summary(BMI)
#checking Unusual Values
range(BMI$Age)
range(BMI$Height)
range(BMI$Weight)
range(BMI$Bmi)
boxplot(BMI$Age, main="Age")
boxplot(BMI$Height, main="Height")
boxplot(BMI$Weight, main="Weight")
boxplot(BMI$Bmi, main="BMI")
# Display potential outlier values
boxplot.stats(BMI$Age)$out
boxplot.stats(BMI$Height)$out
boxplot.stats(BMI$Weight)$out
boxplot.stats(BMI$Bmi)$out

length(boxplot.stats(BMI$Age)$out)
length(boxplot.stats(BMI$Height)$out)
length(boxplot.stats(BMI$Weight)$out)
length(boxplot.stats(BMI$Bmi)$out)
#checking inconsistent formats and data types
unique(BMI$BmiClass)
str(BMI)
#converting variables into appropriate data types
BMI$Age <- as.numeric(BMI$Age)
BMI$Height <- as.numeric(BMI$Height)
BMI$Weight <- as.numeric(BMI$Weight)
BMI$Bmi <- as.numeric(BMI$Bmi)
BMI$BmiClass <- as.factor(BMI$BmiClass)
#BMI validation
calculated_bmi <- BMI$Weight / (BMI$Height^2)

sum(abs(BMI$Bmi - calculated_bmi) > 0.01)

# 9. Check Age and BMI for correlation analysis
summary(BMI$Age)
summary(BMI$Bmi)
plot(BMI$Age, BMI$Bmi,
     main="Age vs BMI",
     xlab="Age",
     ylab="BMI")
# Check missing values
sum(is.na(BMI$Age))
sum(is.na(BMI$Bmi))

#saving the prepared dataset
write.csv(BMI, "/Users/kalyanisure/Downloads/BMI_prepared.csv", row.names = FALSE)
