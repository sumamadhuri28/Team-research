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
# Re-plot points over the grid so they stay visible.
points(bmi_data$Age, bmi_data$Bmi,
       pch = 16, cex = 0.7,
       col = rgb(0.18, 0.44, 0.65, alpha = 0.55))
# Linear trend line.
abline(fit, col = "#C0392B", lwd = 2.5)
# WHO BMI category boundaries, for reference.
abline(h = c(18.5, 25, 30), col = "grey60", lty = 2)
legend("topleft",
       legend = c("Individual (n = 741)",
                  paste0("Linear trend: BMI = ",
                         round(coef(fit)[1], 2), " + ",
                         round(coef(fit)[2], 2), " x Age"),
                  "WHO boundaries: 18.5, 25, 30"),
       col = c(rgb(0.18, 0.44, 0.65, alpha = 0.55), "#C0392B", "grey60"),
       pch = c(16, NA, NA), lty = c(NA, 1, 2), lwd = c(NA, 2.5, 1),
       bty = "n", cex = 0.85)
mtext(paste0("Pearson r = ", round(cor(bmi_data$Age, bmi_data$Bmi), 2),
             "; Spearman rho = ",
             round(cor(bmi_data$Age, bmi_data$Bmi, method = "spearman"), 2),
             "; n = ", n),
      side = 3, line = 0.2, cex = 0.85)
dev.off()

# --- 3. Histogram: Age -------------------------------------------
png(file.path(out_dir, "02_age_histogram.png"),
    width = 2400, height = 1800, res = 300)
par(mar = c(5, 5, 4, 2) + 0.1)
hist(bmi_data$Age,
     breaks = seq(15, 65, by = 5),
     right = FALSE,  # bins are 15-19, 20-24, ..., 60-64
     main = "Distribution of Age",
     xlab = "Age (years)",
     ylab = "Frequency (number of people)",
     col = "#2E6EA6", border = "white",
     xlim = c(15, 65))
abline(v = mean(bmi_data$Age), col = "#C0392B", lwd = 2.5, lty = 1)
abline(v = median(bmi_data$Age), col = "#27AE60", lwd = 2.5, lty = 2)
legend("topright",
       legend = c(paste0("Mean = ", round(mean(bmi_data$Age), 1), " years"),
                  paste0("Median = ", median(bmi_data$Age), " years")),
       col = c("#C0392B", "#27AE60"), lty = c(1, 2), lwd = 2.5,
       bty = "n", cex = 0.9)
dev.off()

# --- 4. Histogram: BMI -------------------------------------------
png(file.path(out_dir, "03_bmi_histogram.png"),
    width = 2400, height = 1800, res = 300)
par(mar = c(5, 5, 4, 2) + 0.1)
hist(bmi_data$Bmi,
     breaks = seq(10, 70, by = 2),
     main = "Distribution of BMI",
     xlab = expression("BMI (kg/m"^2*")"),
     ylab = "Frequency (number of people)",
     col = "#2E6EA6", border = "white",
     xlim = c(10, 70))
abline(v = mean(bmi_data$Bmi), col = "#C0392B", lwd = 2.5, lty = 1)
abline(v = median(bmi_data$Bmi), col = "#27AE60", lwd = 2.5, lty = 2)
abline(v = c(18.5, 25, 30), col = "grey60", lty = 2)
legend("topright",
       legend = c(paste0("Mean = ", round(mean(bmi_data$Bmi), 2)),
                  paste0("Median = ", round(median(bmi_data$Bmi), 2)),
                  "WHO boundaries: 18.5, 25, 30"),
       col = c("#C0392B", "#27AE60", "grey60"),
       lty = c(1, 2, 2), lwd = c(2.5, 2.5, 1),
       bty = "n", cex = 0.9)
dev.off()

cat("Saved:\n")
cat(" - 01_age_vs_bmi_scatter.png\n")
cat(" - 02_age_histogram.png\n")
cat(" - 03_bmi_histogram.png\n")
