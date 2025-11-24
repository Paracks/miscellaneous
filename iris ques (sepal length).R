# Load necessary libraries
library(ggplot2)
library(dplyr)
library(car)
library(rstatix)
library(ggpubr)
library(multcompView)

# Load the iris dataset
data(iris)

# Check structure of dataset
str(iris)

# Rename species for consistency
iris$Species <- as.factor(iris$Species)

# (a) Check Normality of Sepal.Length using Shapiro-Wilk, Histogram, and QQ Plot
shapiro_test_result <- shapiro.test(iris$Sepal.Length)
print(shapiro_test_result)  # Print test result

# Histogram
ggplot(iris, aes(x = Sepal.Length)) + 
  geom_histogram(binwidth = 0.3, fill = "blue", color = "black", alpha = 0.7) +
  facet_wrap(~Species) +
  theme_minimal()

# QQ Plot
ggqqplot(iris, x = "Sepal.Length", facet.by = "Species")

# (b) Creating Community Variable
iris$Community <- rep(rep(paste0("Community-", 1:5), each = 10), times = 3)
iris$Community <- as.factor(iris$Community)

# Boxplot with Facets and Error Bars
ggplot(iris, aes(x = Species, y = Sepal.Length, fill = Species)) +
  geom_boxplot() +
  geom_jitter(width = 0.2, alpha = 0.7) +
  theme_minimal()

# Strip Plot
ggplot(iris, aes(x = Species, y = Sepal.Length, color = Species)) +
  geom_jitter(width = 0.2) +
  theme_minimal()

# One-way ANOVA
anova_result <- aov(Sepal.Length ~ Species, data = iris)
print(summary(anova_result))  # Print test result

# Two-way ANOVA
anova_two_way <- aov(Sepal.Length ~ Species * Community, data = iris)
print(summary(anova_two_way))  # Print test result

# Interaction Plot
interaction.plot(x.factor = iris$Species, trace.factor = iris$Community,
                 response = iris$Sepal.Length, type = "b", col = 1:5, lty = 1:5)

# Kruskal-Wallis Test
kruskal_test_result <- kruskal.test(Sepal.Length ~ Species, data = iris)
print(kruskal_test_result)  # Print test result

# Scheirer-Ray-Hare Test (Alternative to Two-way ANOVA for Non-parametric Data)
library(rcompanion)
scheirer_test_result <- scheirerRayHare(Sepal.Length ~ Species + Community, data = iris)
print(scheirer_test_result)  # Print test result

# Tukey's HSD Post-hoc Test
tukey_result <- TukeyHSD(anova_result)
print(tukey_result)  # Print test result

# Conclusion:
# Each test's results should be interpreted accordingly, determining whether Sepal.Length differs significantly
# across species and communities, while also checking for interaction effects in the two-way ANOVA.

# Interpretation of Results:
# 1. Shapiro-Wilk test checks normality. If p-value < 0.05, data is not normal.
# 2. One-way ANOVA checks if Sepal.Length differs among species. A significant p-value indicates a difference.
# 3. Two-way ANOVA assesses the effect of species and community, and their interaction.
# 4. Kruskal-Wallis test is the non-parametric alternative to ANOVA.
# 5. Scheirer-Ray-Hare test is the non-parametric equivalent of two-way ANOVA.
# 6. Tukey's HSD is used to identify pairwise differences after ANOVA.