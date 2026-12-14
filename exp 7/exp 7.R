# 9/12/2026
# Experiment 7: Logistic Regression - classification and model validation
Hours  <- c(1,2,3,4,5,6,7,8,9,10,2,4,5,6,3,7,8,9,1,5,6,4,7,10)
Attend <- c(50,55,60,72,58,65,80,75,85,90,78,62,70,82,55,68,88,92,65,60,74,80,60,95)
Pass   <- c(0,0,0,0,0,1,1,1,1,1,0,0,1,0,0,0,1,1,0,0,1,1,0,1)
d <- data.frame(Hours, Attend, Pass)
# Train (18 rows) / test (6 rows) split
test_rows <- c(2, 5, 9, 12, 17, 22)
train <- d[-test_rows, ]
test  <- d[test_rows, ]
model <- glm(Pass ~ Hours + Attend, data = train, family = binomial)
cat("Coefficients:\n"); print(round(coef(model), 4))
cat("\nOdds ratios:\n"); print(round(exp(coef(model)), 4))
# Predicted probabilities and classes (threshold 0.5)
prob <- predict(model, test, type = "response")
pred <- ifelse(prob >= 0.5, 1, 0)
cat("\nTest set probabilities and predictions:\n")
print(data.frame(Hours = test$Hours, Attend = test$Attend,
                 Prob = round(prob, 3), Predicted = pred, Actual = test$Pass))
cm <- table(Actual = factor(test$Pass, levels = 0:1),
            Predicted = factor(pred, levels = 0:1))
cat("\nConfusion matrix:\n"); print(cm)
TP <- cm[2,2]; TN <- cm[1,1]; FP <- cm[1,2]; FN <- cm[2,1]
cat("Accuracy :", round((TP + TN) / sum(cm), 3), "\n")
cat("Precision:", round(TP / (TP + FP), 3), "\n")
cat("Recall   :", round(TP / (TP + FN), 3), "\n")
# AUC from rank statistic (probability a positive scores above a negative)
auc <- function(y, p) {
  pos <- p[y == 1]; neg <- p[y == 0]
  mean(outer(pos, neg, ">") + 0.5 * outer(pos, neg, "=="))
}
cat("AUC (test):", round(auc(test$Pass, prob), 3), "\n")
# Probability for a new student
new <- data.frame(Hours = 6, Attend = 70)
cat("\nP(Pass) for 6 hours and 70% attendance:",
    round(predict(model, new, type = "response"), 3), "\n")
# ROC curve on the training data
p_tr <- fitted(model)
th <- sort(unique(c(0, p_tr, 1)), decreasing = TRUE)
tpr <- sapply(th, function(t) mean(p_tr[train$Pass == 1] >= t))
fpr <- sapply(th, function(t) mean(p_tr[train$Pass == 0] >= t))
# ROC graph will display directly in RStudio
plot(fpr, tpr,
     type = "l",
     col = "blue",
     lwd = 2,
     main = "ROC Curve",
     xlab = "False Positive Rate",
     ylab = "True Positive Rate")

abline(0, 1, lty = 2, col = "red")
plot(fpr, tpr, type = "l", lwd = 2, col = "blue", xlab = "False positive rate",
     ylab = "True positive rate", main = "ROC curve (training data)")
abline(0, 1, lty = 2)
