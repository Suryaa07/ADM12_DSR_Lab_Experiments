# Step 1: Create dataset
emp <- data.frame(
  Age = c(23,25,27,28,30,32,34,35,38,40,42,45,48,50,55),
  
  Experience = c(1,2,3,4,6,8,9,10,13,15,17,20,22,25,30),
  
  Salary = c(28,30,34,36,42,48,50,54,62,68,74,80,86,92,250)
)

# Step 2: Inspect data
str(emp)
summary(emp)

# Step 3: Calculate mean, median and mode
get_mode <- function(x)
  as.numeric(names(which.max(table(x))))

mean(emp$Salary)
median(emp$Salary)
get_mode(emp$Salary)

# Step 4: Calculate dispersion
range(emp$Salary)
var(emp$Salary)
sd(emp$Salary)

q <- quantile(emp$Salary)
print(q)

IQR(emp$Salary)

# Step 5: Detect outliers
lower <- q[2] - 1.5 * IQR(emp$Salary)
upper <- q[4] + 1.5 * IQR(emp$Salary)

emp$Salary[emp$Salary < lower |
             emp$Salary > upper]

boxplot.stats(emp$Salary)$out

# Step 6: Correlation
cor(emp$Experience,emp$Salary)

cor(emp)

# Step 7: Interpret skewness
if(mean(emp$Salary) > median(emp$Salary))
  cat("Right positive skew")
else
  cat("Left negative skew")
