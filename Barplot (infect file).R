#for horizontal plot

data <- read.table("infect.txt", sep = "\t")

barplot(data$V2, names.arg = data$V3, horiz = TRUE, main = "Bar plot for different cell lines", las = 1,
        xlab = "V2", ylab = "Cell Line Names", col = blues9, cex.names = 0.5)
# name.arg is used to give labels to the bars
#cex.names is used to change the font size of these labels