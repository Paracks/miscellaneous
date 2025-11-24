# Load required libraries
library(ggplot2)
library(GGally)
library(car)
library(lmtest)
library(MASS)
library(scatterplot3d)

# Load dataset
data(mtcars)

# ------------------------
# SIMPLE LINEAR REGRESSION (SLR)
# ------------------------
slr_model <- lm(mpg ~ hp, data = mtcars)
summary(slr_model)

# Scatter plot with regression line for SLR
ggplot(mtcars, aes(x = hp, y = mpg)) +
  geom_point(color = "blue", size = 3) +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  ggtitle("Simple Linear Regression: MPG vs HP")

# ------------------------
# MULTIPLE LINEAR REGRESSION (MLR)
# ------------------------
mlr_model <- lm(mpg ~ hp + wt + disp, data = mtcars)
summary(mlr_model)

# 3D Scatter Plot for Multi-Linear Regression
scatterplot3d(mtcars$hp, mtcars$wt, mtcars$mpg, pch = 16, color = "blue",
              xlab = "Horsepower (HP)", ylab = "Weight (WT)", zlab = "Miles Per Gallon (MPG)",
              main = "3D Scatter Plot: MPG vs HP & WT")

# Predicted MPG vs Actual MPG
ggplot(data.frame(actual = mtcars$mpg, predicted = predict(mlr_model)),
       aes(x = actual, y = predicted)) +
  geom_point(color = "red") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  ggtitle("Actual vs Predicted MPG (MLR Model)")

# ------------------------
# MODEL DIAGNOSTICS
# ------------------------

# Residuals vs Fitted Plot
ggplot(data.frame(fitted = fitted(mlr_model), residuals = residuals(mlr_model)),
       aes(x = fitted, y = residuals)) +
  geom_point(color = "darkred") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  ggtitle("Residuals vs Fitted Values")

# Q-Q Plot for Residuals
ggplot(data.frame(residuals = residuals(mlr_model)), aes(sample = residuals)) +
  stat_qq() + stat_qq_line() + ggtitle("Q-Q Plot for Residuals")

# Histogram of Residuals
ggplot(data.frame(residuals = residuals(mlr_model)), aes(x = residuals)) +
  geom_histogram(bins = 10, fill = "skyblue", color = "black") +
  ggtitle("Histogram of Residuals")

# Scale-Location Plot (Checks Homoscedasticity)
ggplot(data.frame(fitted = fitted(mlr_model), sqrt_res = sqrt(abs(residuals(mlr_model)))),
       aes(x = fitted, y = sqrt_res)) +
  geom_point(color = "darkblue") +
  geom_smooth(method = "loess", color = "red") +
  ggtitle("Scale-Location Plot")

# ------------------------
# ADDITIONAL PLOTS
# ------------------------

# Interaction Plot for Multi-Linear Regression
ggplot(mtcars, aes(x = hp, y = mpg, color = as.factor(wt))) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = FALSE) +
  ggtitle("Interaction: HP & WT vs MPG")

# Pair Plot to visualize relationships
ggpairs(mtcars, columns = c("mpg", "hp", "wt", "disp"))

# ------------------------
# MODEL PERFORMANCE METRICS
# ------------------------
r_squared <- summary(mlr_model)$r.squared
adjusted_r_squared <- summary(mlr_model)$adj.r.squared
rmse <- sqrt(mean(residuals(mlr_model)^2))

cat("R-squared:", r_squared, "\n")
cat("Adjusted R-squared:", adjusted_r_squared, "\n")
cat("RMSE:", rmse, "\n")

# ------------------------
# MODEL ASSUMPTIONS TESTING (UPDATED)
# ------------------------

# 1. **Normality of Residuals** (Shapiro-Wilk Test)
shapiro_test <- shapiro.test(residuals(mlr_model))
cat("Shapiro-Wilk Normality Test p-value:", shapiro_test$p.value, "\n")

# 2. **Homoscedasticity Check (Breusch-Pagan Test)**
bptest_result <- bptest(mlr_model)
cat("Breusch-Pagan Test p-value:", bptest_result$p.value, "\n")

# 3. **Variance Homogeneity (Bartlett’s Test)**
# Bartlett’s test requires a categorical grouping, so we create a factor variable for weight
mtcars$wt_group <- cut(mtcars$wt, breaks = 3, labels = c("Low", "Medium", "High"))
bartlett_test <- bartlett.test(mpg ~ wt_group, data = mtcars)
cat("Bartlett’s Test p-value:", bartlett_test$p.value, "\n")

# ------------------------
# PLOTS FOR ASSUMPTION TESTS
# ------------------------

# Normal Q-Q Plot (Alternative using Base R)
qqnorm(residuals(mlr_model))
qqline(residuals(mlr_model), col = "red")

# Histogram of Residuals with Density Curve
ggplot(data.frame(residuals = residuals(mlr_model)), aes(x = residuals)) +
  geom_histogram(aes(y = after_stat(density)), bins = 10, fill = "lightblue", color = "black") +
  geom_density(color = "red") +
  ggtitle("Histogram of Residuals with Density Curve")

# Breusch-Pagan Residuals vs Fitted Plot
ggplot(data.frame(fitted = fitted(mlr_model), residuals = residuals(mlr_model)),
       aes(x = fitted, y = abs(residuals))) +
  geom_point(color = "purple") +
  geom_smooth(method = "loess", color = "black") +
  ggtitle("Breusch-Pagan Test: Residuals vs Fitted")

