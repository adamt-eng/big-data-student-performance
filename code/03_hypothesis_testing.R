library(lattice)

student_data <- read.csv("data/student_performance_clean.csv", header = TRUE)

x <- student_data$G3[student_data$higher == "yes"]
y <- student_data$G3[student_data$higher == "no"]
length(x)
length(y)

pooled.var <- function(x, y)
{
  nx <- length(x)
  ny <- length(y)
  stdx <- sd(x)
  stdy <- sd(y)
  num <- (nx - 1) * stdx^2 + (ny - 1) * stdy^2
  denom <- nx + ny - 2
  (num / denom) * (1 / nx + 1 / ny)
}

mx <- mean(x)
mx
my <- mean(y)
my
mx - my
pooled.var(x, y)

tstat <- (mx - my) / sqrt(pooled.var(x, y))
tstat

t.test(x, y, var.equal = T)

aggregate(x = student_data$G3, by = list(student_data$studytime), FUN = "mean")
boxplot(G3 ~ as.factor(studytime), data = student_data, col = rainbow(4),
        xlab = "Weekly study time (1: <2 h, 2: 2-5 h, 3: 5-10 h, 4: >10 h)", ylab = "Final grade G3",
        main = "Final Grade per Study Time Group")
model <- aov(G3 ~ as.factor(studytime), data = student_data)
summary(model)
TukeyHSD(model)
densityplot(~ G3, group = as.factor(studytime), data = student_data, auto.key = T,
            main = "Final Grade Density per Study Time Group")

aggregate(x = student_data$G3, by = list(student_data$failures), FUN = "mean")
model2 <- aov(G3 ~ as.factor(failures), data = student_data)
summary(model2)
TukeyHSD(model2)
