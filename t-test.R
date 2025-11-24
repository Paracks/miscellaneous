class_marks <- c(rnorm(62, mean = 60), 30, 58)

mean(class_marks)

t.test(class_marks, mu = 59, alternative = "greater")