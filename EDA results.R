### Load necessary libraries
# 'datasets' package is built-in in R, but loading it explicitly for clarity
library(datasets)

### Load the iris dataset
data(iris)

### Basic Exploration
# Check the structure of the dataset
str(iris)

# Display the first few rows to understand the data
data_summary <- head(iris)
data_summary

# Check for missing values
sum(is.na(iris))

### Descriptive Statistics
# Calculate summary statistics for Sepal.Length and Sepal.Width
sepal_length_summary <- summary(iris$Sepal.Length)
sepal_width_summary <- summary(iris$Sepal.Width)
sepal_length_summary
sepal_width_summary

### Visualization
# Scatter plot to visualize the relationship between Sepal.Length and Sepal.Width
plot(iris$Sepal.Length, iris$Sepal.Width,
     main = "Scatterplot of Sepal Length vs Sepal Width",
     xlab = "Sepal Length (cm)",
     ylab = "Sepal Width (cm)",
     col = iris$Species,
     pch = 19)
legend("topright", legend = levels(iris$Species), col = 1:3, pch = 19)

### Normality Check
# Shapiro-Wilk test for normality
shapiro_test_length <- shapiro.test(iris$Sepal.Length)
shapiro_test_width <- shapiro.test(iris$Sepal.Width)
shapiro_test_length
shapiro_test_width

# Visual check with histograms
hist(iris$Sepal.Length, main = "Histogram of Sepal Length", xlab = "Sepal Length", col = "skyblue")
hist(iris$Sepal.Width, main = "Histogram of Sepal Width", xlab = "Sepal Width", col = "lightgreen")

### Statistical Test: Paired t-test
# Since Sepal.Length and Sepal.Width are measurements on the same flowers, we use a paired t-test
paired_t_test <- t.test(iris$Sepal.Length, iris$Sepal.Width, paired = TRUE)
paired_t_test

### Statistical Test: Wilcoxon Signed-Rank Test
# If the normality assumption is violated, we perform a non-parametric test
wilcoxon_test <- wilcox.test(iris$Sepal.Length, iris$Sepal.Width, paired = TRUE)
wilcoxon_test

### Statistical Test: One-Way ANOVA
# ANOVA to test if Sepal.Length differs across species
anova_sepal_length <- aov(Sepal.Length ~ Species, data = iris)
summary(anova_sepal_length)

# ANOVA to test if Sepal.Width differs across species
anova_sepal_width <- aov(Sepal.Width ~ Species, data = iris)
summary(anova_sepal_width)

### Exploratory Data Analysis (EDA)
# The following steps are used to uncover patterns and relationships within the iris dataset.

# 1. Pairs Plot: Visualize pairwise relationships among all numeric measurements.
pairs(iris[, 1:4],
      col = as.numeric(iris$Species),
      main = "Pairs Plot of Iris Measurements")
# Inference: The pairs plot reveals that Petal.Length and Petal.Width show clear separations between species,
# particularly for Setosa, while Sepal measurements show more overlap.

# 2. Boxplots: Compare the distribution of each measurement across species.
par(mfrow = c(2, 2))  # Arrange plots in a 2x2 grid.
boxplot(Sepal.Length ~ Species, data = iris,
        main = "Sepal Length by Species",
        col = c("lightblue", "lightgreen", "pink"))
boxplot(Sepal.Width ~ Species, data = iris,
        main = "Sepal Width by Species",
        col = c("lightblue", "lightgreen", "pink"))
boxplot(Petal.Length ~ Species, data = iris,
        main = "Petal Length by Species",
        col = c("lightblue", "lightgreen", "pink"))
boxplot(Petal.Width ~ Species, data = iris,
        main = "Petal Width by Species",
        col = c("lightblue", "lightgreen", "pink"))
par(mfrow = c(1, 1))  # Reset the plotting layout.
# Inference: Boxplots show that Setosa has consistently smaller petal measurements, while Virginica tends to have the largest values.

# 3. Correlation Matrix: Compute correlations among the numeric measurements.
cor_matrix <- cor(iris[, 1:4])
print(cor_matrix)
# Inference: Petal.Length and Petal.Width have a very high positive correlation, suggesting these features might be redundant.

# 4. Principal Component Analysis (PCA): Identify underlying patterns in the data.
pca_result <- prcomp(iris[, 1:4], scale = TRUE)
summary(pca_result)
# Plot the first two principal components.
plot(pca_result$x[, 1:2],
     col = as.numeric(iris$Species),
     pch = 19,
     main = "PCA of Iris Dataset (PC1 vs PC2)",
     xlab = "PC1",
     ylab = "PC2")
legend("topright", legend = levels(iris$Species), col = 1:3, pch = 19)
# Inference: PCA shows that Setosa is clearly separated from Versicolor and Virginica, indicating distinct features.

# 5. Density Plots: Overlay density plots to examine distribution differences for Sepal.Length.
plot(density(iris$Sepal.Length[iris$Species == "setosa"]),
     col = "red",
     main = "Density of Sepal Length by Species",
     xlab = "Sepal Length (cm)",
     lwd = 2)
lines(density(iris$Sepal.Length[iris$Species == "versicolor"]),
      col = "blue",
      lwd = 2)
lines(density(iris$Sepal.Length[iris$Species == "virginica"]),
      col = "green",
      lwd = 2)
legend("topright", legend = c("setosa", "versicolor", "virginica"),
       col = c("red", "blue", "green"),
       lwd = 2)
# Inference: The density plots highlight that Setosa’s sepal length is distinctly smaller compared to the other species.

### Inferences
# 1. Normality:
#    - Shapiro-Wilk test p-values > 0.05 indicate normal distribution.
#    - If not, rely on the Wilcoxon test.
# 2. Comparison between Sepal.Length and Sepal.Width:
#    - A paired t-test or Wilcoxon test helps determine if there's a significant difference.
# 3. ANOVA:
#    - A significant p-value (< 0.05) indicates that at least one species has a different mean for the measurement.
# 4. EDA Insights:
#    - The pairs plot and boxplots reveal that certain features, especially Petal measurements,
#      vary distinctly among species.
#    - The PCA plot shows that Setosa is well-separated from Versicolor and Virginica,
#      which tend to overlap, suggesting that Setosa has distinct characteristics.
#    - The correlation matrix highlights strong relationships, such as between Petal.Length and Petal.Width.

# Print conclusions based on tests
cat("\nINFERENCES:\n")
if (shapiro_test_length$p.value > 0.05 && shapiro_test_width$p.value > 0.05) {
  cat("Both Sepal.Length and Sepal.Width are normally distributed.\n")
} else {
  cat("At least one of the variables is not normally distributed.\n")
}

if (paired_t_test$p.value < 0.05) {
  cat("The paired t-test suggests a significant difference between Sepal.Length and Sepal.Width.\n")
} else {
  cat("The paired t-test suggests no significant difference between Sepal.Length and Sepal.Width.\n")
}

if (wilcoxon_test$p.value < 0.05) {
  cat("The Wilcoxon test suggests a significant difference between Sepal.Length and Sepal.Width.\n")
} else {
  cat("The Wilcoxon test suggests no significant difference between Sepal.Length and Sepal.Width.\n")
}

if (summary(anova_sepal_length)[[1]]$`Pr(>F)`[1] < 0.05) {
  cat("The ANOVA test indicates a significant difference in Sepal.Length across species.\n")
} else {
  cat("The ANOVA test indicates no significant difference in Sepal.Length across species.\n")
}

if (summary(anova_sepal_width)[[1]]$`Pr(>F)`[1] < 0.05) {
  cat("The ANOVA test indicates a significant difference in Sepal.Width across species.\n")
} else {
  cat("The ANOVA test indicates no significant difference in Sepal.Width across species.\n")
}

# End of analysis
