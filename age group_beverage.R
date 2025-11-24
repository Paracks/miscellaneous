# Load necessary libraries
set.seed(123)  # Ensure reproducibility

# Define the number of individuals
n <- 300

# Define the possible categories
beverages <- c("Coffee", "Tea", "Juice", "Soda")
age_groups <- c("Young", "Middle", "Senior")

# Generate random survey data with probabilities
survey_data <- data.frame(
  ID = 1:n,
  Favorite_Beverage = sample(beverages, n, replace = TRUE, prob = c(0.4, 0.3, 0.2, 0.1)),
  Age_Group = sample(age_groups, n, replace = TRUE, prob = c(0.5, 0.3, 0.2))
)

# Display the first few rows
head(survey_data)

# Create a contingency table summarizing beverage preferences across age groups
contingency_table <- table(survey_data$Favorite_Beverage, survey_data$Age_Group)
print("Contingency Table:")
print(contingency_table)

# Perform Chi-square test
chi_test <- chisq.test(contingency_table)

# Print test results
print("Chi-square Test Results:")
print(chi_test)

# Print observed and expected frequencies
print("Observed Frequencies:")
print(chi_test$observed)

print("Expected Frequencies:")
print(chi_test$expected)

# Validate assumptions of the chi-square test
# 1. Expected frequencies should be >= 5 in most cases
print("Minimum Expected Frequency:")
print(min(chi_test$expected))

# If any expected frequency is less than 5, it may violate the assumption
if (min(chi_test$expected) < 5) {
  print("Warning: Some expected frequencies are below 5. Consider using Fisher's Exact Test.")
} else {
  print("Assumption met: All expected frequencies are >= 5.")
}

# 2. Independence assumption
print("Independence Assumption: Assumed valid since survey responses are randomly assigned.")

# Interpretation:
# - If the p-value < 0.05, we reject the null hypothesis and conclude that beverage preference depends on age group.
# - If p-value > 0.05, we fail to reject the null hypothesis, meaning beverage preference is independent of age group.
