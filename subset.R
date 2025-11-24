mf <- data.frame(roll_number = 1:10000,
                 Attendance = sample(1:100, 10000, replace = TRUE),
                 Marks = sample(0:100, 10000, replace = TRUE)
                 )
# Add new coloumn grades based on marks
mf$grade <- ifelse(mf$Marks >= 75, "A",
                   ifelse(mf$Marks >=60, "B",
                          ifelse(mf$Marks >=50, "C",
                                 ifelse(mf$Marks >=40, "D", "F"))))
subset1 <- mf[mf$Marks > 40,]
subset2 <- mf[mf$grade == "A",]
subset3 <- mf[mf$grade == "B" & mf$Attendance == 20,]

options(max.print = 10000)

# Print subsets individually for better output in console because the data frames ,as well as the subsets have a lot of entries 
print(subset1)
print(subset2)
print(subset3)