mf <- data.frame(roll_no = 1:5,
                       attendance=c('80%', '90%', '99%', '50%', '66%'),
                       marks=c('95', '90', '46', '88', '75'),
                       grade=c('A', 'A', 'C', 'A', 'B+'),
                       pass=c(T,T,T,T,T))
print(Student_marks)
mf[mf $ marks > 40]
mf[mf $ grade == "A"]
