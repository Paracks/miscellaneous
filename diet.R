# Load necessary libraries
library(ggplot2)
library(dplyr)
library(car)
library(rstatix)
library(tidyr)

# ---- 1. CREATE DATAFRAME FROM TEXT ---- #

diet_data_text <- "
id,gender,age,height,diet.type,initial.weight,final.weight
1,Female,22,159,A,58,54.2
2,Female,46,192,A,60,54
3,Female,55,170,A,64,63.3
4,Female,33,171,A,64,61.1
5,Female,50,170,A,65,62.2
6,Female,50,201,A,66,64
7,Female,37,174,A,67,65
8,Female,28,176,A,69,60.5
9,Female,28,165,A,70,68.1
10,Female,45,165,A,70,66.9
11,Female,60,173,A,72,70.5
12,Female,48,156,A,72,69
13,Female,41,163,A,72,68.4
14,Female,37,167,A,82,81.1
27,Female,44,174,B,58,60.1
28,Female,37,172,B,58,56
29,Female,41,165,B,59,57.3
30,Female,43,171,B,61,56.7
31,Female,20,169,B,62,55
32,Female,51,174,B,63,62.4
33,Female,31,163,B,63,60.3
34,Female,54,173,B,63,59.4
35,Female,50,166,B,65,62
36,Female,48,163,B,66,64
37,Female,16,165,B,68,63.8
38,Female,37,167,B,68,63.3
39,Female,30,161,B,76,72.7
40,Female,29,169,B,77,77.5
52,Female,51,165,C,60,53
53,Female,35,169,C,62,56.4
54,Female,21,159,C,64,60.6
55,Female,22,169,C,65,58.2
56,Female,36,160,C,66,58.2
57,Female,20,169,C,67,61.6
58,Female,35,163,C,67,60.2
59,Female,45,155,C,69,61.8
60,Female,58,141,C,70,63
61,Female,37,170,C,70,62.7
62,Female,31,170,C,72,71.1
63,Female,35,171,C,72,64.4
64,Female,56,171,C,73,68.9
65,Female,48,153,C,75,68.7
66,Female,41,157,C,76,71
15,Male,39,168,A,71,71.6
16,Male,31,158,A,72,70.9
17,Male,40,173,A,74,69.5
18,Male,50,160,A,78,73.9
19,Male,43,162,A,80,71
20,Male,25,165,A,80,77.6
21,Male,52,177,A,83,79.1
22,Male,42,166,A,85,81.5
23,Male,39,166,A,87,81.9
24,Male,40,190,A,88,84.5
41,Male,51,191,B,71,66.8
42,Male,38,199,B,75,72.6
43,Male,54,196,B,75,69.2
44,Male,33,190,B,76,72.5
45,Male,45,160,B,78,72.7
46,Male,37,194,B,78,76.3
47,Male,44,163,B,79,73.6
48,Male,40,171,B,79,72.9
49,Male,37,198,B,79,71.1
50,Male,39,180,B,80,81.4
51,Male,31,182,B,80,75.7
67,Male,36,155,C,71,68.5
68,Male,47,179,C,73,72.1
69,Male,29,166,C,76,72.5
70,Male,37,173,C,78,77.5
71,Male,31,177,C,78,75.2
72,Male,26,179,C,78,69.4
73,Male,40,179,C,79,74.5
74,Male,35,183,C,83,80.2
75,Male,49,177,C,84,79.9
76,Male,28,164,C,85,79.7
77,Male,40,167,C,87,77.8
78,Male,51,175,C,88,81.9
"

# Read data
diet_data <- read.csv(text=diet_data_text, stringsAsFactors=TRUE)

# Compute weight change
diet_data$weight_change <- diet_data$final.weight - diet_data$initial.weight

# ---- 2. CHECK NORMALITY ---- #
shapiro_change <- shapiro.test(diet_data$weight_change)
print(shapiro_change)

cat("\nShapiro-Wilk Test for Normality:\n")
if (shapiro_change$p.value > 0.05) {
  cat("The data is normally distributed (p =", shapiro_change$p.value, ").\n")
} else {
  cat("The data is NOT normally distributed (p =", shapiro_change$p.value, ").\n")
}

# ---- 3. HOMOGENEITY OF VARIANCE ---- #
levene_test <- leveneTest(weight_change ~ gender * diet.type, data=diet_data)
print(levene_test)

cat("\nLevene's Test for Homogeneity of Variance:\n")
if (levene_test$"Pr(>F)"[1] > 0.05) {
  cat("The variances are homogeneous (p =", levene_test$"Pr(>F)"[1], ").\n")
} else {
  cat("The variances are NOT homogeneous (p =", levene_test$"Pr(>F)"[1], ").\n")
}

# ---- 4. ANOVA & NON-PARAMETRIC TESTS ---- #
anova_oneway <- aov(weight_change ~ diet.type, data=diet_data)
print(summary(anova_oneway))

anova_twoway <- aov(weight_change ~ gender * diet.type, data=diet_data)
print(summary(anova_twoway))

kruskal_test <- kruskal.test(weight_change ~ diet.type, data=diet_data)
print(kruskal_test)

tukey_test <- TukeyHSD(anova_twoway)
print(tukey_test)

# Final Conclusion
if (shapiro_change$p.value > 0.05 & levene_test$"Pr(>F)"[1] > 0.05) {
  cat("\nData is parametric. ANOVA results should be interpreted.\n")
  cat("\nANOVA suggests:\n")
  print(summary(anova_twoway))

  cat("\nTukey's HSD test results:\n")
  print(tukey_test)
      
} else {
  cat("\nData is non-parametric. Kruskal-Wallis test results should be interpreted.\n")
  cat("Kruskal-Wallis test result:\n", kruskal_test, "\n")
}

# Histogram
hist_plot <- ggplot(diet_data, aes(x=weight_change)) +
  geom_histogram(binwidth=2, fill="blue", alpha=0.6, color="black") +
  ggtitle("Histogram of Weight Change") +
  theme_minimal()
print(hist_plot)

# QQ Plot
qq_plot <- ggplot(diet_data, aes(sample=weight_change)) +
  geom_qq() + geom_qq_line() +
  ggtitle("QQ Plot of Weight Change") +
  theme_minimal()
print(qq_plot)

# ---- HOMOGENEITY OF VARIANCE ---- #
levene_test <- leveneTest(weight_change ~ diet.type * gender, data=diet_data)
print(levene_test)


# ---- VISUALIZATIONS ---- #
# Strip Plot
strip_plot <- ggplot(diet_data, aes(x=diet.type, y=weight_change, color=gender)) +
  geom_jitter(width=0.2, alpha=0.7) +
  theme_minimal() +
  ggtitle("Strip Plot of Weight Change by Diet Type and Gender")
print(strip_plot)

# Boxplot with facets and error bars
box_plot <- ggplot(diet_data, aes(x=diet.type, y=weight_change, fill=gender)) +
  geom_boxplot(outlier.shape=NA, alpha=0.6) +
  geom_jitter(aes(color=gender), width=0.2, alpha=0.7) +
  stat_summary(fun.data = "mean_cl_normal", geom = "errorbar", width = 0.2) +
  facet_wrap(~gender) +
  theme_minimal() +
  ggtitle("Boxplot of Weight Change by Diet and Gender")
print(box_plot)

# Interaction Plot
interaction.plot(diet_data$diet.type, diet_data$gender, diet_data$weight_change,
                 col = c("red", "blue"), type = "b", pch = c(16, 17),
                 xlab = "Diet Type", ylab = "Weight Change",
                 main = "Two-Way Interaction: Diet Type vs Gender")

# ggplot2 Multi-Way Interaction Plot (Recommended)
multiway_plot <- ggplot(diet_data, aes(x=diet.type, y=weight_change, color=gender, group=gender)) +
  geom_point(size=3) +  
  geom_line(aes(linetype=gender)) + 
  facet_wrap(~gender, scales="free") +
  theme_minimal() +
  ggtitle("Multi-Way Interaction: Diet Type vs Gender on Weight Change") +
  labs(x="Diet Type", y="Weight Change") +
  theme(legend.position="bottom")
print(multiway_plot)

# ---- CONCLUSION ---- #
if (shapiro_test$p.value > 0.05 & levene_test$"Pr(>F)"[1] > 0.05) {
  cat("\nData is parametric. Use ANOVA.\n")
} else {
  cat("\nData is non-parametric. Use Kruskal-Wallis.\n")
}
