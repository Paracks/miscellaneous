# Load necessary libraries
library(ggplot2)
library(car)

# Set seed for reproducibility
set.seed(42)

# Define levels of independent variables
caffeine_levels <- c("Low", "High")
sleep_levels <- c("Normal", "Deprived")

# Define number of subjects per group
n_per_group <- 30

# Define means and standard deviations with interaction effects
means <- matrix(c(350, 420, 300, 390), nrow = 2, byrow = TRUE)  # Interaction assumed
sd_value <- 40  # Standard deviation for all groups

# Create a data frame with combinations of factors
data <- expand.grid(Caffeine_Intake = caffeine_levels, Sleep_Deprivation = sleep_levels, Replicate = 1:n_per_group)

# Generate reaction time values correctly
data$Reaction_Time <- with(data, rnorm(nrow(data), 
                                       mean = means[match(Caffeine_Intake, caffeine_levels), 
                                                    match(Sleep_Deprivation, sleep_levels)], 
                                       sd = sd_value))


# Perform two-way ANOVA
anova_model <- aov(Reaction_Time ~ Caffeine_Intake * Sleep_Deprivation, data = data)
summary(anova_model)

# Interaction plot
interaction.plot(data$Caffeine_Intake, data$Sleep_Deprivation, data$Reaction_Time,
                 col = c("red", "blue"), lwd = 2, 
                 xlab = "Caffeine Intake", ylab = "Reaction Time (ms)",
                 main = "Interaction Plot: Caffeine Intake & Sleep Deprivation")

# Check ANOVA assumptions
# 1. Normality assumption
shapiro.test(residuals(anova_model))

# Histogram of residuals
hist(residuals(anova_model), main = "Histogram of Residuals", xlab = "Residuals", col = "lightblue", border = "black")

# QQ plot of residuals
qqnorm(residuals(anova_model))
qqline(residuals(anova_model), col = "red")

# 2. Homogeneity of variance (Levene's Test)
library(car)
leveneTest(Reaction_Time ~ Caffeine_Intake * Sleep_Deprivation, data = data)

# 3. Independence is assumed due to random sampling

# Interpretation:
# - If the interaction term is significant, the effect of caffeine depends on sleep deprivation.
# - If main effects are significant but interaction isn't, each factor independently affects reaction time.
# - If assumptions are violated, consider transformations or non-parametric tests.

# Discussion of Results:
# - If the interaction effect is significant, it means the impact of caffeine intake on reaction time differs depending on sleep deprivation levels.
# - A significant main effect of caffeine intake indicates a difference in reaction time between low and high caffeine conditions.
# - A significant main effect of sleep deprivation indicates that normal vs. deprived sleep significantly influences reaction time.
# - If the interaction plot shows non-parallel lines, it suggests an interaction between the two factors, meaning the effect of one variable depends on the level of the other.
# - If the normality assumption is violated, transformations (e.g., log transformation) or non-parametric alternatives (e.g., Kruskal-Wallis test) may be needed.
# - If variance homogeneity is violated, robust ANOVA methods or Welch’s ANOVA can be considered.
# - The independence assumption is ensured through proper randomization and study design.
