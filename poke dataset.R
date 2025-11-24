# Load necessary libraries
library(ggplot2)

# Read the dataset
df <- read.csv("pokemon.csv")

# Select only numeric columns and remove NAs
num_cols <- sapply(df, is.numeric)
df_num <- df[, num_cols]
df_num <- na.omit(df_num)  # Remove rows with NA values

# Standardize the data
df_scaled <- scale(df_num)

# Perform PCA
pca_result <- prcomp(df_scaled, center = TRUE, scale. = TRUE)

# Create scree plot data
scree_data <- data.frame(
  PC = 1:length(pca_result$sdev),
  Variance = (pca_result$sdev)^2 / sum((pca_result$sdev)^2)
)

# Generate the scree plot with a red line tracking the tops of the bars
ggplot(scree_data, aes(x = PC)) +
  geom_bar(aes(y = Variance), stat = "identity", fill = "steelblue", alpha = 0.7) +
  geom_line(aes(y = Variance), color = "red", size = 1.2) +  # Now follows bar tops
  geom_point(aes(y = Variance), color = "red", size = 2) +
  scale_x_continuous(breaks = scree_data$PC) +  
  labs(title = "Scree Plot with Variance Tracking Line", 
       x = "Principal Components", 
       y = "Proportion of Variance Explained") +
  theme_minimal()


# Biplot
ggbiplot(pca_result, labels = rownames(df_num), ellipse = TRUE)

# Loadings plot
loadings <- as.data.frame(pca_result$rotation[, 1:2])
loadings$Feature <- rownames(loadings)
ggplot(loadings, aes(x = Feature, y = PC1)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Loadings Plot for PC1", x = "Features", y = "Loading")

# Pairs plot
ggpairs(df_num, columns = 1:5)  # Adjust number of columns as needed
