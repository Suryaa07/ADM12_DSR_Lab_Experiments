# Step 1: Data Collection
Roll_No <- 101:110

Name <- c("Asha","Bala","Charan","Divya","Eswar",
          "Farah","Gopal","Hema","Imran","Janani")

Department <- c("CSE","IT","CSE","ECE","IT",
                "CSE","ECE","IT","ECE","CSE")

Attendance <- c(92,78,85,60,95,70,55,88,65,98)

Marks <- c(81,55,68,32,90,47,28,74,39,93)

students <- data.frame(Roll_No,Name,Department,
                       Attendance,Marks)

# Step 2: Inspect the data
str(students)
head(students)
dim(students)
names(students)
summary(students)

# Step 3: Data Preparation
students$Result <- ifelse(Marks >= 40,"Pass","Fail")

students$Attendance_Level <-
  ifelse(Attendance >= 75,"High","Low")

print(students)

# Step 4: Data Exploration
table(students$Result)

aggregate(Marks ~ Department,
          data=students,FUN=mean)

tapply(Marks,students$Attendance_Level,mean)

cor(Attendance,Marks)

# Step 5: Interpretation
cat("High attendance students score higher on average")

# Applications
cat("\nApplications: Healthcare, Retail, Finance")
