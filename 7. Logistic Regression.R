# 1. Create dataset
data <- data.frame(
  Hours = c(1,2,3,4,5,6,7,8,2,3,4,5,
            6,7,8,9,1,3,5,7,9,4,6,8),
  Attend = c(40,50,55,60,65,70,75,80,45,55,60,65,
             70,75,85,90,35,50,68,78,95,58,72,88),
  Pass = c(0,0,0,0,1,1,1,1,0,0,0,1,
           1,1,1,1,0,0,1,1,1,0,1,1)
)

# 2. Split data
train <- data[1:18, ]
test <- data[19:24, ]

# 3. Build logistic regression model
model <- glm(Pass ~ Hours + Attend,
             data=train, family=binomial)

# Coefficients and odds ratios
coef(model)
exp(coef(model))

# 4. Predict probabilities and classify
prob <- predict(model, test, type="response")
pred <- ifelse(prob >= 0.5, 1, 0)

print(data.frame(Actual=test$Pass,
                 Probability=prob,
                 Predicted=pred))

# 5. Confusion matrix
cm <- table(Actual=test$Pass, Predicted=pred)
print(cm)

accuracy <- sum(diag(cm))/sum(cm)
precision <- cm["1","1"]/sum(cm[,"1"])
recall <- cm["1","1"]/sum(cm["1",])

cat("Accuracy:", accuracy)
cat("\nPrecision:", precision)
cat("\nRecall:", recall)

# 6. AUC and ROC curve

install.packages("pROC")
library(pROC)

roc_obj <- roc(test$Pass, prob)
cat("\nAUC:", auc(roc_obj))

plot(roc_obj, col="blue", main="ROC Curve")

# Predict new student
new <- data.frame(Hours=6, Attend=80)
predict(model, new, type="response")

