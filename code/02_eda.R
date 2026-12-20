library(lattice)

student_data <- read.csv("data/student_performance_clean.csv", header = TRUE)

summary(student_data[, c("G1", "G2", "G3", "absences")])
sd(student_data$G3)
IQR(student_data$G3)

cor(student_data[, c("G1", "G2", "failures", "studytime", "absences", "Medu", "Walc", "G3")])[, "G3"]

hist(student_data$G3, col = "lightblue", xlab = "Final grade G3 (0-20)", main = "Final Grade Histogram",
     breaks = seq(0, 20, by = 1))

hist(student_data$G3, prob = TRUE, col = "grey", xlab = "Final grade G3", main = "Final Grade Density",
     breaks = seq(0, 20, by = 1))
lines(density(student_data$G3), col = "blue", lwd = 2)

boxplot(student_data$G1, student_data$G2, student_data$G3, names = c("G1", "G2", "G3"),
        col = rainbow(3), ylab = "Grade (0-20)", main = "Period Grades Boxplot")

summary(student_data$absences)
IQR(student_data$absences)
boxplot(student_data$absences, col = "orange", ylab = "Number of absences", main = "Absences Boxplot")
rug(student_data$absences, side = 2)

slices <- table(student_data$pass)
lbls <- paste(names(slices), slices)
pie(slices, labels = lbls, col = c("tomato", "lightgreen"), main = "Pie Chart of Pass / Fail")

boxplot(G3 ~ studytime, data = student_data, col = rainbow(4),
        names = c("<2 h", "2-5 h", "5-10 h", ">10 h"),
        xlab = "Weekly study time", ylab = "Final grade G3", main = "Final Grade by Weekly Study Time")

AvgG3PerFailures <- aggregate(student_data$G3, list(student_data$failures), mean)
AvgG3PerFailures
table(student_data$failures)
barplot(AvgG3PerFailures$x, names.arg = AvgG3PerFailures$Group.1, col = "lightblue",
        xlab = "Number of past class failures", ylab = "Average final grade G3",
        main = "Average Final Grade per Number of Past Failures")

AvgG3PerMedu <- aggregate(student_data$G3, list(student_data$Medu), mean)
AvgG3PerMedu
table(student_data$Medu)
barplot(AvgG3PerMedu$x, names.arg = c("0 none", "1 primary", "2 5th-9th", "3 secondary", "4 higher"),
        col = rainbow(5), xlab = "Mother's education (Medu)", ylab = "Average final grade G3",
        main = "Average Final Grade per Mother's Education")

pass_higher <- table(student_data$pass, student_data$higher)
pass_higher
barplot(pass_higher, col = c("tomato", "lightgreen"), legend = T, beside = T,
        names.arg = c("higher = no", "higher = yes"), ylab = "Number of students",
        main = "Pass / Fail by Plan to Take Higher Education")

par(mfrow = c(1, 2))
plot(student_data$G1, student_data$G3, xlab = "First period grade G1", ylab = "Final grade G3",
     main = "G1 vs G3", col = "blue")
plot(student_data$G2, student_data$G3, xlab = "Second period grade G2", ylab = "Final grade G3",
     main = "G2 vs G3", col = "darkgreen")
par(mfrow = c(1, 1))

plot(student_data[c("G1", "G2", "G3", "absences", "failures", "studytime")])

AvgG3PerMjob <- aggregate(student_data$G3, list(student_data$Mjob), mean)
AvgG3PerMjob
dotchart(AvgG3PerMjob$x, labels = AvgG3PerMjob$Group.1, cex = 1.1,
         main = "Average Final Grade per Mother's Job", xlab = "Average final grade G3")

AvgG3PerWalc <- aggregate(student_data$G3, list(student_data$Walc), mean)
AvgG3PerWalc
barplot(AvgG3PerWalc$x, names.arg = c("1 very low", "2", "3", "4", "5 very high"), col = heat.colors(5),
        xlab = "Weekend alcohol consumption (Walc)", ylab = "Average final grade G3",
        main = "Average Final Grade per Weekend Alcohol Consumption")

densityplot(~ G3, group = higher, data = student_data, auto.key = T,
            main = "Final Grade Density (groups: wants higher education)")
