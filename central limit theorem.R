# Set seed for reproducibility
set.seed(123)

# Step 1: Generate a dataset from an exponential distribution with rate λ = 2
n <- 10000  # Number of observations
lambda <- 2  # Rate parameter
original_data <- rexp(n, rate = lambda)

# Step 2: Draw 1,000 random samples of size 30 and calculate their means
sample_size <- 30
num_samples <- 1000
sample_means <- replicate(num_samples, mean(rexp(sample_size, rate = lambda)))

# Step 3: Plot histogram of the original dataset
par(mfrow = c(1, 2))  # Set plotting area to 1 row, 2 columns

hist(original_data, breaks = 50, col = "skyblue", main = "Histogram of Original Data",
     xlab = "Value", border = "black", probability = TRUE)
lines(density(original_data), col = "red", lwd = 2)

# Step 4: Plot histogram of the sample means
hist(sample_means, breaks = 50, col = "lightgreen", main = "Histogram of Sample Means",
     xlab = "Sample Mean", border = "black", probability = TRUE)
lines(density(sample_means), col = "blue", lwd = 2)

# Step 5: Compare distributions
cat("Original Data Mean:", mean(original_data), "\n")
cat("Original Data Standard Deviation:", sd(original_data), "\n")
cat("Sample Means Mean:", mean(sample_means), "\n")
cat("Sample Means Standard Deviation:", sd(sample_means), "\n")
