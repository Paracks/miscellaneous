# Load dataset
data(mtcars)

# Fit Simple Linear Regression Model
slr_model <- lm(mpg ~ hp, data = mtcars)

# Model summary
summary(slr_model)

# Predict MPG for new horsepower values
new_data <- data.frame(hp = c(110, 150))
predicted_mpg <- predict(slr_model, new_data)

# Print Predictions
print(predicted_mpg)

# Visualization of Linear Regression
library(ggplot2)

ggplot(mtcars, aes(x = hp, y = mpg)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Simple Linear Regression: MPG vs HP", x = "Horsepower (HP)", y = "Miles Per Gallon (MPG)") +
  theme_minimal()
