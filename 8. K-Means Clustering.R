# 1. Create customer dataset
data <- data.frame(
  Customer = 1:20,
  Income = c(15,18,20,22,25,28,30,32,35,38,
             60,62,65,68,70,72,75,78,80,85),
  Spending = c(80,85,78,75,70,72,68,65,60,62,
               30,35,25,28,20,22,18,15,12,10)
)

# Scale variables
x <- scale(data[,2:3])

# 2. Elbow method
wss <- sapply(1:6, function(k)
  kmeans(x, centers=k, nstart=25)$tot.withinss)

plot(1:6, wss, type="b", main="Elbow Method",
     xlab="Number of Clusters (K)",
     ylab="Within Cluster Sum of Squares")

# 3. Silhouette method
library(cluster)

sil <- sapply(2:5, function(k) {
  km <- kmeans(x, centers=k, nstart=25)
  mean(silhouette(km$cluster, dist(x))[,3])
})

print(sil)

# 4. Final K-Means model (choose k=2)
set.seed(123)
km <- kmeans(x, centers=2, nstart=25)

# 5. Display results
print(km$size)

# Cluster centres in original units
centres <- sweep(km$centers, 2,
                 attr(x,"scaled:scale"), "*")
centres <- sweep(centres, 2,
                 attr(x,"scaled:center"), "+")
print(centres)

cat("Between SS / Total SS:",
    km$betweenss/km$totss)

data$Cluster <- km$cluster
print(data)

# 6. Save plots as PNG
png("Kmeans_plots.png", width=1000, height=500)

par(mfrow=c(1,2))

plot(1:6, wss, type="b",
     main="Elbow Plot", xlab="K",
     ylab="WSS")

plot(x, col=km$cluster, pch=19,
     main="Customer Clusters",
     xlab="Scaled Income",
     ylab="Scaled Spending")

points(km$centers, col=1:2, pch=8, cex=2)

dev.off()
