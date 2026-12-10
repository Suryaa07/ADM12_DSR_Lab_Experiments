
# EXPERIMENT 15: Matrix Multiplication using MapReduce
library(recommenderlab)
library(Matrix)

data("MovieLense", package="recommenderlab")

# Check whether metadata loaded
head(MovieLenseMeta)

# STEP 1: Create sparse matrices R and G
R <- as(MovieLense, "dgCMatrix")
g <- setdiff(names(MovieLenseMeta), c("title","year","url"))
G <- as.matrix(MovieLenseMeta[, g])
storage.mode(G) <- "numeric"
rownames(G) <- colnames(R)

r <- summary(R)
a <- data.frame(i=r$i, j=r$j, v=r$x)

z <- which(G != 0, arr.ind=TRUE)
b <- data.frame(j=z[,1], k=z[,2], v=G[z])

# STEP 2: Two-pass method - Job 1
x <- merge(a, b, by="j")
job1 <- data.frame(i=x$i, k=x$k, p=x$v.x*x$v.y)

# STEP 3: Two-pass method - Job 2
key <- paste(job1$i, job1$k)
s <- rowsum(job1$p, key)
ij <- do.call(rbind, strsplit(rownames(s), " "))

P <- matrix(0, nrow(R), ncol(G))
P[cbind(as.integer(ij[,1]), as.integer(ij[,2]))] <- s[,1]

# STEP 4: One-pass method (first 200 users)
u <- 200
ar <- a[a$i <= u, ]

mr <- data.frame(
  i=rep(ar$i, each=ncol(G)),
  k=rep(seq_len(ncol(G)), times=nrow(ar)),
  j=rep(ar$j, each=ncol(G)), v=rep(ar$v, each=ncol(G)))

mg <- data.frame(
  i=rep(seq_len(u), times=nrow(b)),
  k=rep(b$k, each=u), j=rep(b$j, each=u),
  v=rep(b$v, each=u))

m <- merge(mr, mg, by=c("i","k","j"))
out <- aggregate(v.x*v.y ~ i+k, m, sum)

Q <- matrix(0, u, ncol(G))
Q[cbind(out$i, out$k)] <- out[,3]

# STEP 5: Verify both methods
actual <- as.matrix(R %*% G)
cat("Two-pass correct:", all.equal(P, actual,
                                   check.attributes=FALSE), "\n")
cat("One-pass correct:", all.equal(Q, actual[1:u,],
                                   check.attributes=FALSE), "\n")

# STEP 6: Compare key-value pairs
cat("Two-pass pairs:", nrow(a)+nrow(b)+nrow(job1), "\n")
cat("One-pass pairs:", nrow(a)*ncol(G)+nrow(b)*nrow(R), "\n")

# STEP 7: Find each user's top genre
top <- g[max.col(actual, ties.method="first")]
print(sort(table(top), decreasing=TRUE))
