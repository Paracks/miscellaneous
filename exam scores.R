# Set seed for reproducibility
set.seed(123)

# Generate exam scores (normally distributed, mean = 75, SD = 10)
exam_scores <- rnorm(200, mean = 75, sd = 10)

# Generate study hours (uniformly distributed between 10 and 50 hours)
study_hours <- runif(200, min = 10, max = 50)

# Create a dataframe
student_data <- data.frame(Student_ID = 1:200,
                           Exam_Score = exam_scores,
                           Study_Hours = study_hours)

# Display the first few rows
head(student_data)

# ------------------- Data Visualization -------------------

# Histogram of Exam Scores
hist(student_data$Exam_Score, 
     main = "Distribution of Exam Scores", 
     xlab = "Exam Score", 
     col = "skyblue", 
     border = "black", 
     breaks = 15)

# Boxplot of Exam Scores
boxplot(student_data$Exam_Score, 
        main = "Boxplot of Exam Scores", 
        ylab = "Exam Score", 
        col = "lightgreen", 
        border = "black")

# Identify outliers in Exam Scores
outliers <- boxplot.stats(student_data$Exam_Score)$out
print("Outliers in Exam Scores:")
print(outliers)

# Barplot of Study Hours (Binned)
study_bins <- cut(student_data$Study_Hours, breaks = seq(10, 50, by = 5))
study_counts <- table(study_bins)
barplot(study_counts, 
        main = "Barplot of Study Hours (Binned)", 
        xlab = "Study Hours (Grouped)", 
        ylab = "Frequency", 
        col = "orange")

# Scatter Plot: Study Hours vs. Exam Scores
plot(student_data$Study_Hours, student_data$Exam_Score, 
     main = "Study Hours vs Exam Scores", 
     xlab = "Study Hours", 
     ylab = "Exam Score", 
     col = "blue", 
     pch = 16)

# Adding a trend line (linear regression)
abline(lm(Exam_Score ~ Study_Hours, data = student_data), col = "red", lwd = 2)

# ------------------- Statistical Tests -------------------

# Shapiro-Wilk Normality Test for Exam Scores
shapiro_test <- shapiro.test(student_data$Exam_Score)
print("Shapiro-Wilk Normality Test for Exam Scores:")
print(shapiro_test)

# Shapiro-Wilk Normality Test for Study Hours
shapiro_test_hours <- shapiro.test(student_data$Study_Hours)
print("Shapiro-Wilk Normality Test for Study Hours:")
print(shapiro_test_hours)

# Correlation test between Study Hours and Exam Scores
correlation_test <- cor.test(student_data$Study_Hours, student_data$Exam_Score)
print("Correlation between Study Hours and Exam Scores:")
print(correlation_test)

# Checking independence using Durbin-Watson Test (for regression residuals)
library(lmtest)
lm_model <- lm(Exam_Score ~ Study_Hours, data = student_data)
dw_test <- dwtest(lm_model)
print("Durbin-Watson Test for Independence:")
print(dw_test)

# QQ-plot for Exam Scores
qqnorm(student_data$Exam_Score)
qqline(student_data$Exam_Score, col = "red")
