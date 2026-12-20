library(party)
library(e1071)

student_data <- read.csv("data/student_performance_clean.csv", header = TRUE)
student_data$pass <- as.factor(student_data$pass)
student_data$higher <- as.factor(student_data$higher)
student_data$schoolsup <- as.factor(student_data$schoolsup)
student_data$sex <- as.factor(student_data$sex)

ind <- sample(2, nrow(student_data), prob = c(0.7, 0.3), replace = TRUE)
train.data <- student_data[ind == 1, ]
test.data <- student_data[ind == 2, ]
nrow(train.data)
nrow(test.data)
table(test.data$pass)

student.tree <- ctree(pass ~ G1 + G2 + failures + absences + studytime + higher, data = train.data)
student.tree
plot(student.tree, type = "simple")
testPred <- predict(student.tree, newdata = test.data)
tab <- table(testPred, test.data$pass)
tab
tree_acc_A <- (tab[1, 1] + tab[2, 2]) / sum(tab)
tree_acc_A

svm_model <- svm(pass ~ G1 + G2 + failures + absences + studytime + higher, data = train.data, kernel = "radial")
pred <- predict(svm_model, test.data)
tab <- table(Predicted = pred, Actual = test.data$pass)
tab
svm_acc_A <- (tab[1, 1] + tab[2, 2]) / sum(tab)
svm_acc_A

Classifier <- naiveBayes(pass ~ G1 + G2 + failures + absences + studytime + higher, data = train.data)
Output <- predict(Classifier, test.data)
tab <- table(Output, test.data$pass)
tab
nb_acc_A <- (tab[1, 1] + tab[2, 2]) / sum(tab)
nb_acc_A

student.tree2 <- ctree(pass ~ failures + absences + studytime + higher + schoolsup + sex + age + Medu + Fedu + goout + Dalc + Walc,
                       data = train.data)
student.tree2
plot(student.tree2, type = "simple")
testPred <- predict(student.tree2, newdata = test.data)
tab <- table(testPred, test.data$pass)
tab
tree_acc_B <- (tab[1, 1] + tab[2, 2]) / sum(tab)
tree_acc_B

svm_model2 <- svm(pass ~ failures + absences + studytime + higher + schoolsup + sex + age + Medu + Fedu + goout + Dalc + Walc,
                  data = train.data, kernel = "radial")
pred <- predict(svm_model2, test.data)
tab <- table(Predicted = pred, Actual = test.data$pass)
tab
svm_acc_B <- (tab[1, 1] + tab[2, 2]) / sum(tab)
svm_acc_B

Classifier2 <- naiveBayes(pass ~ failures + absences + studytime + higher + schoolsup + sex + age + Medu + Fedu + goout + Dalc + Walc,
                          data = train.data)
Output <- predict(Classifier2, test.data)
tab <- table(Output, test.data$pass)
tab
nb_acc_B <- (tab[1, 1] + tab[2, 2]) / sum(tab)
nb_acc_B

results <- data.frame(Model = c("Decision Tree", "SVM", "Naive Bayes"),
                      With_G1_G2 = c(tree_acc_A, svm_acc_A, nb_acc_A),
                      Without_G1_G2 = c(tree_acc_B, svm_acc_B, nb_acc_B))
results
barplot(matrix(c(tree_acc_A, svm_acc_A, nb_acc_A, tree_acc_B, svm_acc_B, nb_acc_B), nrow = 3),
        names.arg = c("With G1, G2", "Without G1, G2"), col = rainbow(3), legend = c("Decision Tree", "SVM", "Naive Bayes"),
        beside = T, ylim = c(0, 1), ylab = "Accuracy", main = "Test Accuracy of the Classifiers")

newdata <- student_data[c("G3", "absences", "G1", "G2")]
kc <- kmeans(newdata, 3)
kc
kc$centers
table(student_data$pass, kc$cluster)
plot(newdata$G3, newdata$absences, col = kc$cluster, xlab = "Final grade G3", ylab = "Absences",
     main = "K-means Clusters (k = 3)")
points(kc$centers, col = 1:3, pch = 8, cex = 2)
