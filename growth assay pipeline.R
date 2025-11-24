# Load necessary libraries
library(readxl)
library(dplyr)
library(ggplot2)
# library(zoo) # No longer needed as we are not calculating rolling means

# Read the Excel file
data <- read_excel("noco_currated_11062025.xlsx")

# Extract time points
time <- data[[1]]  # Assuming the first column is time

# Define sample groups
sample_groups <- list(
  WT1 = c("A1", "A2", "A3"),
  WT2 = c("A4", "A5", "A6"),
  WT3 = c("A7", "A8", "A9"),
  WT4 = c("A10", "A11", "A12"),
  Mut1 = c("B1", "B2", "B3"),
  Mut2 = c("B4", "B5", "B6"),
  Mut3 = c("B7", "B8", "B9"),
  Mut4 = c("B10", "B11", "B12")
)

# Function to calculate mean OD600 for triplicates
calculate_mean_od <- function(columns) {
  rowMeans(data[columns], na.rm = TRUE)
}

# Calculate mean OD600 for each sample
mean_od_list <- lapply(sample_groups, calculate_mean_od)

# Function to calculate standard deviation for triplicates
calculate_sd_od <- function(columns) {
  apply(data[columns], 1, sd, na.rm = TRUE)
}

# Calculate standard deviation for each sample
sd_od_list <- lapply(sample_groups, calculate_sd_od)

# --- Updated Plotting Loop ---
# This loop now plots OD600 vs. Time

for (i in 1:4) {
  wt_name <- paste0("WT", i)
  mut_name <- paste0("Mut", i)
  
  # Create data frames for plotting
  # Combine time, mean OD, and SD for each group
  wt_data <- data.frame(
    Time = time,
    OD600 = mean_od_list[[wt_name]],
    SD = sd_od_list[[wt_name]],
    Strain = "Wild-type"
  )
  
  mut_data <- data.frame(
    Time = time,
    OD600 = mean_od_list[[mut_name]],
    SD = sd_od_list[[mut_name]],
    Strain = "ΔCaj1"
  )
  
  # Combine data for plotting
  plot_data <- rbind(wt_data, mut_data)
  
  # Create the growth curve plot with error ribbons
  p <- ggplot(plot_data, aes(x = Time, y = OD600, color = Strain, fill = Strain)) +
    geom_line(size = 1) +
    geom_ribbon(aes(ymin = OD600 - SD, ymax = OD600 + SD), alpha = 0.2, color = NA) +
    labs(title = paste("Sample", i, ": Growth Curve (OD600 vs. Time)"),
         x = "Time", # ggplot will label this as 'hours' if 'time' is a POSIXct object
         y = "Mean OD600") +
    theme_minimal()
  
  print(p)
}