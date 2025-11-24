Life_expectancy <- read.csv("life_expectancy_years.csv")

countries <- c("India", "China", "Japan", "Australia")
filtered_data <- Life_expectancy[Life_expectancy$country %in% countries,]

clean_filtered_data <- na.omit(filtered_data)

Years <- 1800:2100

plot(Years,clean_filtered_data[clean_filtered_data$country == "India", 2:302],
     main = "Life Expectancy Data",
     xlab = "Years", ylab = "Life expectancy (Age)" , type = "l", xlim = c(1800,2100),
     ylim = c(0,100), col = "red", lwd = 2)


lines(Years, clean_filtered_data[clean_filtered_data$country == "China", 2:302], col = "blue", lwd = 2,)
lines(Years, clean_filtered_data[clean_filtered_data$country == "Japan", 2:302], col = "pink",lwd = 2)
lines(Years, clean_filtered_data[clean_filtered_data$country == "Australia", 2:302], col = "green",lwd = 2)

legend("topleft", legend = c("India", "China", "Japan", "Australia"),
       col = c("red", "blue", "pink", "green"), lty = 1, lwd = 2, border = "black")

grid(col = "lightgray", lty = "dotted")

