# 1. Create dataset
data <- data.frame(
  Hours = c(2,3,4,5,6,7,8,2,3,4,5,6,7,8,9),
  Attendance = c(60,65,70,75,80,85,90,55,68,72,78,82,88,92,95),
  Marks = c(40,45,50,55,65,70,80,38,48,52,60,68,75,85,95)
)

data
# 2. Split into training and testing data
train <- data[1:12, ]
test <- data[13:15, ]

# 3. Build regression models
m1 <- lm(Marks ~ Hours, data=train)
m2 <- lm(Marks ~ Hours + Attendance, data=train)

# Display coefficients
coef(m1)
coef(m2)

# 4. Evaluate models
rmse <- function(a,b) sqrt(mean((a-b)^2))

p1 <- predict(m1, train)
p2 <- predict(m2, train)

t1 <- predict(m1, test)
t2 <- predict(m2, test)

results <- data.frame(
  Model=c("Simple","Multiple"),
  R2=c(summary(m1)$r.squared, summary(m2)$r.squared),
  Adjusted_R2=c(summary(m1)$adj.r.squared,
                summary(m2)$adj.r.squared),
  Train_RMSE=c(rmse(train$Marks,p1),
               rmse(train$Marks,p2)),
  Test_RMSE=c(rmse(test$Marks,t1),
              rmse(test$Marks,t2)),
  AIC=c(AIC(m1),AIC(m2))
)

print(results)

# 5. Predict new student marks
new <- data.frame(Hours=6, Attendance=85)
predict(m2, new)

# Actual vs predicted test marks
data.frame(
  Actual=test$Marks,
  Simple=t1,
  Multiple=t2
)

# 6. Regression and residual plots
png("regression_plots.png", width=1000, height=500)

par(mfrow=c(1,2))

plot(train$Hours, train$Marks,
     main="Regression Line",
     xlab="Hours", ylab="Marks")
abline(m1, col="red", lwd=2)

plot(p2, train$Marks-p2,
     main="Residual Plot",
     xlab="Predicted Marks", ylab="Residuals")
abline(h=0, col="red")

dev.off()
