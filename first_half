# ============================================================
# BMI dataset — Age vs BMI visualisations
# Data: bmi.csv (741 rows)
# Columns: Age, Height, Weight, Bmi, BmiClass
# Output: three PNG files (300 dpi, report-ready)
# Run from any directory with:
#   Rscript bmi_visualisations.R
# ============================================================

# --- 1. Load data ------------------------------------------------
# Edit this path if bmi.csv is in a different folder.
data_file <- "~/workspace/user/files/bmi.csv"
bmi_data <- read.csv(data_file)

# Keep only the two variables needed, dropping any missing values.
bmi_data <- bmi_data[!is.na(bmi_data$Age) & !is.na(bmi_data$Bmi), ]

n <- nrow(bmi_data)
cat("Rows analysed:", n, "\n")
cat("Age:  range", range(bmi_data$Age),
    " mean", round(mean(bmi_data$Age), 2),
    " median", median(bmi_data$Age), "\n")
cat("BMI:  range", round(range(bmi_data$Bmi), 2),
    " mean", round(mean(bmi_data$Bmi), 2),
    " median", round(median(bmi_data$Bmi), 2), "\n")
cat("Pearson r (Age, BMI):", round(cor(bmi_data$Age, bmi_data$Bmi), 3), "\n")
cat("Spearman rho (Age, BMI):",
    round(cor(bmi_data$Age, bmi_data$Bmi, method = "spearman"), 3), "\n")
print(summary(bmi_data$Age))
print(summary(bmi_data$Bmi))

# Linear trend used on the scatter plot.
fit <- lm(Bmi ~ Age, data = bmi_data)
print(summary(fit))

# Output folder: the working directory.
# Run the script from the folder that should hold the PNG files, e.g.
#   cd <folder-with-this-script> && Rscript bmi_visualisations.R
out_dir <- getwd()

# --- 2. Scatter plot: Age vs BMI ---------------------------------
png(file.path(out_dir, "01_age_vs_bmi_scatter.png"),
    width = 2400, height = 1800, res = 300)
par(mar = c(5, 5, 4, 2) + 0.1)
plot(bmi_data$Age, bmi_data$Bmi,
     main = "Age versus BMI",
     xlab = "Age (years)",
     ylab = expression("BMI (kg/m"^2*")"),
     pch = 16, cex = 0.7,
     col = rgb(0.18, 0.44, 0.65, alpha = 0.55),
     xlim = c(10, 65), ylim = c(10, 70))
grid(col = "grey90", lty = 1)
