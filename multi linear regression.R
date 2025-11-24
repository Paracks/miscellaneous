# Load necessary libraries
library(ggplot2)
library(car)
library(ggpubr)

# Load the dataset
data(mtcars)

# Fit a Multiple Linear Regression Model
mlr_model <- lm(mpg ~ hp + wt + disp, data = mtcars)

# Display model summary
summary(mlr_model)

# Function to generate diagnostic plots using ggplot2
plot_diagnostics <- function(model) {
  # 1. Residuals vs Fitted
  p1 <- ggplot(data = data.frame(Fitted = fitted(model), Residuals = residuals(model)), 
               aes(x = Fitted, y = Residuals)) +
    geom_point(color = "blue") +
    geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
    labs(title = "Residuals vs Fitted", x = "Fitted Values", y = "Residuals") +
    theme_minimal()
  
  # 2. Q-Q Plot (Normality Check)
  p2 <- ggplot(data.frame(Sample = residuals(model)), aes(sample = Sample)) +
    stat_qq(color = "blue") +
    stat_qq_line(color = "red") +
    labs(title = "Q-Q Plot", x = "Theoretical Quantiles", y = "Sample Quantiles") +
    theme_minimal()
  
  # 3. Scale-Location Plot (Homoscedasticity Check)
  p3 <- ggplot(data = data.frame(Fitted = fitted(model), Scaled_Residuals = sqrt(abs(residuals(model)))), 
               aes(x = Fitted, y = Scaled_Residuals)) +
    geom_point(color = "blue") +
    geom_smooth(method = "loess", color = "red", se = FALSE) +
    labs(title = "Scale-Location Plot", x = "Fitted Values", y = "√|Standardized Residuals|") +
    theme_minimal()
  
  # 4. Residuals vs Leverage (Influence Plot)
  p4 <- ggplot(data.frame(Leverage = hatvalues(model), Residuals = residuals(model)), 
               aes(x = Leverage, y = Residuals)) +
    geom_point(color = "blue") +
    geom_smooth(method = "loess", color = "red", se = FALSE) +
    labs(title = "Residuals vs Leverage", x = "Leverage", y = "Residuals") +
    theme_minimal()
  
  # Arrange plots in a 2x2 grid
  ggarrange(p1, p2, p3, p4, ncol = 2, nrow = 2)
}

# Generate diagnostic plots without overlap
plot_diagnostics(mlr_model)

# Predict MPG for new data
new_data <- data.frame(hp = c(110, 150), wt = c(2.5, 3.0), disp = c(200, 250))
predicted_mpg <- predict(mlr_model, new_data)

# Print Predictions
print(predicted_mpg)

# Visualization: Actual vs Predicted Values
ggplot(mtcars, aes(x = predict(mlr_model), y = mpg, label = rownames(mtcars))) +
  geom_point(color = "blue", size = 3) +
  geom_abline(slope = 1, intercept = 0, col = "red", linetype = "dashed") +
  geom_text(vjust = -1, hjust = 1, size = 3, angle = 20) +
  labs(title = "Actual vs Predicted MPG", x = "Predicted MPG", y = "Actual MPG") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # Rotate x-axis labels
