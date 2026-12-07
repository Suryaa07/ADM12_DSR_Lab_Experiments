# Step 1: Generate data
set.seed(123)
n <- 40

Marks <- round(pmin(pmax(rnorm(n,62,15),20),100))
Attendance <- round(pmin(pmax(Marks+rnorm(n,10,8),40),100))

Department <- sample(c("CSE","IT","ECE"),n,replace=TRUE)

Grade <- cut(Marks,
             breaks=c(0,40,60,80,101),
             labels=c("D","C","B","A"),
             right=FALSE,ordered_result=TRUE)

students <- data.frame(Marks,Attendance,Department,Grade)

# Step 2: Classify data
str(students)

# Step 3: Frequency distribution
classes <- cut(Marks,breaks=seq(20,100,by=10),
               right=FALSE,include.lowest=TRUE)

freq <- table(classes)

fd <- data.frame(Class=names(freq),
                 Frequency=as.vector(freq))

fd$Relative <- round(fd$Frequency/sum(fd$Frequency),3)
fd$Cumulative <- cumsum(fd$Frequency)

print(fd)

# Step 4: Draw graphs
png("exp4_plots.png",width=1400,height=800,res=120)
par(mfrow=c(2,3))

# Histogram and frequency polygon
h <- hist(Marks,breaks=seq(20,100,by=10),
          right=FALSE,col="skyblue",
          main="Histogram of Marks",
          xlab="Marks",ylab="Frequency")

lines(c(h$mids[1]-10,h$mids,tail(h$mids,1)+10),
      c(0,h$counts,0),type="b",col="red")

# Bar chart
barplot(table(Department),col=c("tomato","gold","seagreen"),
        main="Department Count",
        xlab="Department",ylab="Count")

# Pie chart
g <- table(Grade)
pie(g,main="Grade Distribution",
    col=rainbow(length(g)))

# Boxplot
boxplot(Marks~Department,data=students,
        main="Marks by Department",
        xlab="Department",ylab="Marks")

# Scatter plot
plot(Attendance,Marks,pch=19,col="purple",
     main="Marks vs Attendance",
     xlab="Attendance",ylab="Marks")

abline(lm(Marks~Attendance,data=students))

# Ogive
plot(seq(20,100,by=10),c(0,cumsum(h$counts)),
     type="b",col="darkgreen",
     main="Ogive",
     xlab="Upper Class Limit",
     ylab="Cumulative Frequency")

dev.off()
