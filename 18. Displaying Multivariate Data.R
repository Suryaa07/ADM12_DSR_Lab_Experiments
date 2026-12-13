
library(ISLR2)
library(MASS)
library(scatterplot3d)

data(Auto)
auto <- Auto
auto$origin <- factor(auto$origin, labels=c("USA","Europe","Japan"))

# 1. Scatterplot matrix
pairs(auto[,c("mpg","weight","horsepower","year")])

# 2. Conditional plots
coplot(mpg ~ weight | year, data=auto)
coplot(mpg ~ weight | origin, data=auto)

# 3. Compare average MPG by origin and year
avg <- with(auto, tapply(mpg, list(year, origin), mean))
matplot(as.numeric(rownames(avg)), avg, type="b",
        col=1:3, lty=1, xlab="Year", ylab="Average MPG")
legend("topleft", colnames(avg), col=1:3, lty=1)

# 4. Star plot
stars(auto[1:10, c("mpg","weight","horsepower","acceleration")])

# 5. Parallel coordinates
parcoord(auto[1:30, c("mpg","weight","horsepower","acceleration")])

# 6. Mosaic plot
mosaicplot(table(auto$cylinders, auto$origin))

# 7. Three-dimensional plot
scatterplot3d(auto$weight, auto$horsepower, auto$mpg,
              xlab="Weight", ylab="Horsepower", zlab="MPG")
