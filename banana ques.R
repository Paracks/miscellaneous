# Load necessary libraries
library(ggplot2)
library(dplyr)
library(car)
library(rstatix)
library(ggpubr)

# Load the dataset
data <- read.table(text = "density block fertilizer yield
1 1 1 177.2287
2 2 1 177.55
1 3 1 176.4085
2 4 1 177.7036
1 1 1 177.1255
2 2 1 176.7783
1 3 1 176.7463
2 4 1 177.0612
1 1 1 176.2749
2 2 1 177.9672
1 3 1 176.6013
2 4 1 177.0305
1 1 1 177.4795
2 2 1 176.8741
1 3 1 176.1144
2 4 1 176.0084
1 1 1 176.1083
2 2 1 178.3574
1 3 1 177.2624
2 4 1 176.9188
1 1 1 176.239
2 2 1 176.5731
1 3 1 176.0393
2 4 1 176.8179
1 1 1 176.1606
2 2 1 177.2264
1 3 1 175.9385
2 4 1 177.1649
1 1 1 175.3608
2 2 1 177.277
1 3 1 175.9454
2 4 1 175.8828
1 1 2 176.4793
2 2 2 176.0443
1 3 2 177.4125
2 4 2 177.3608
1 1 2 177.3855
2 2 2 176.9758
1 3 2 177.3798
2 4 2 177.998
1 1 2 176.4349
2 2 2 176.9333
1 3 2 175.9835
2 4 2 177.0341
1 1 2 176.4368
2 2 2 176.0677
1 3 2 177.121
2 4 2 177.1977
1 1 2 176.6037
2 2 2 177.2082
1 3 2 177.1488
2 4 2 176.8191
1 1 2 176.9991
2 2 2 178.1346
1 3 2 176.4292
2 4 2 176.6683
1 1 2 176.8959
2 2 2 177.7795
1 3 2 176.4145
2 4 2 176.8789
1 1 2 177.5807
2 2 2 176.9573
1 3 2 175.7475
2 4 2 177.3526
1 1 3 177.1042
2 2 3 178.0796
1 3 3 176.9034
2 4 3 177.5403
1 1 3 177.0327
2 2 3 178.286
1 3 3 176.4054
2 4 3 176.4308
1 1 3 177.3963
2 2 3 176.9256
1 3 3 177.055
2 4 3 177.3442
1 1 3 177.1284
2 2 3 177.1683
1 3 3 176.3539
2 4 3 179.0609
1 1 3 176.3005
2 2 3 177.5934
1 3 3 177.1152
2 4 3 177.7945
1 1 3 177.004
2 2 3 178.0369
1 3 3 177.7014
2 4 3 177.6328
1 1 3 177.6523
2 2 3 177.1004
1 3 3 177.188
2 4 3 177.4053
1 1 3 178.1416
2 2 3 177.7106
1 3 3 177.6873
2 4 3 177.1182", header=TRUE)

# Convert categorical variables to factors
data$density <- as.factor(data$density)
data$block <- as.factor(data$block)
data$fertilizer <- as.factor(data$fertilizer)

# Summary Statistics
summary(data)

# Boxplots to visualize distribution
ggplot(data, aes(x = density, y = yield, fill = density)) + 
  geom_boxplot() +
  theme_minimal()

ggplot(data, aes(x = fertilizer, y = yield, fill = fertilizer)) + 
  geom_boxplot() +
  theme_minimal()

# Check Normality (Shapiro-Wilk Test)
shapiro_test_result <- shapiro.test(data$yield)
print(shapiro_test_result)

# QQ Plot
ggqqplot(data, x = "yield")

# Check Homogeneity of Variance (Levene's Test)
levene_test_result <- leveneTest(yield ~ density * block * fertilizer, data = data)
print(levene_test_result)

# One-way ANOVA (Effect of Density, Block, and Fertilizer separately)
anova_density <- aov(yield ~ density, data = data)
anova_block <- aov(yield ~ block, data = data)
anova_fertilizer <- aov(yield ~ fertilizer, data = data)

print(summary(anova_density))
print(summary(anova_block))
print(summary(anova_fertilizer))

# Two-way ANOVA (Considering interactions)
anova_two_way <- aov(yield ~ density * fertilizer, data = data)
print(summary(anova_two_way))

# Three-way ANOVA (Density, Block, and Fertilizer with interactions)
anova_three_way <- aov(yield ~ density * block * fertilizer, data = data)
print(summary(anova_three_way))

# Kruskal-Wallis Test (Non-parametric alternative to ANOVA)
kruskal_test_density <- kruskal.test(yield ~ density, data = data)
kruskal_test_fertilizer <- kruskal.test(yield ~ fertilizer, data = data)
kruskal_test_block <- kruskal.test(yield ~ block, data = data)

print(kruskal_test_density)
print(kruskal_test_fertilizer)
print(kruskal_test_block)

# Interaction Plot
interaction.plot(x.factor = data$density, trace.factor = data$fertilizer,
                 response = data$yield, type = "b", col = 1:3, lty = 1:3)

# Tukey's HSD (Post-hoc Test)
tukey_result <- TukeyHSD(anova_three_way)
print(tukey_result)
