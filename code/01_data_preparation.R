student_data <- read.csv("data/raw/student-por.csv", sep = ";", na.strings = "", header = TRUE)

dim(student_data)
names(student_data)
str(student_data)
summary(student_data)

sum(is.na(student_data))


range(student_data$age)
range(student_data$absences)
range(student_data$G1)
range(student_data$G2)
range(student_data$G3)

yes_no_cols <- c("schoolsup", "famsup", "paid", "activities", "nursery", "higher", "internet", "romantic")
for (col in yes_no_cols)
{
  print(col)
  print(table(student_data[, col]))
}

zero_final <- student_data[student_data$G3 == 0 & student_data$G1 > 0, ]
nrow(zero_final)
zero_final[, c("G1", "G2", "G3", "absences", "failures")]
sum(zero_final$G2 == 0)
sum(student_data$absences == 0)

student_data$pass <- ifelse(student_data$G3 >= 10, "pass", "fail")
table(student_data$pass)

write.csv(student_data, "data/student_performance_clean.csv", row.names = FALSE)
dim(student_data)
