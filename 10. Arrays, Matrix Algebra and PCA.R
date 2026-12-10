
# EXPERIMENT 10: Arrays, Matrix Algebra and PCA

# STEP 1: Array operations and Simpson's paradox
A <- UCBAdmissions

print(dim(A))
print(A[, , "A"])

overall <- apply(A, c(1, 2), sum)
rate <- overall["Admitted", ] / colSums(overall)
print(rate)

dept_rate <- apply(A, c(2, 3),
                   function(x) x["Admitted"] / sum(x))
print(round(dept_rate, 3))

print(colnames(dept_rate)[
  dept_rate["Female", ] > dept_rate["Male", ]
])

print(apply(A, c(2, 3), sum))

B <- aperm(A, c(3, 2, 1))
print(dim(B))

barplot(dept_rate, beside = TRUE, legend = TRUE,
        xlab = "Department", ylab = "Admission Rate")


# STEP 2: Regression using normal equations
y <- longley$Employed

X <- cbind(1, as.matrix(
  longley[, names(longley) != "Employed"]
))

beta1 <- solve(crossprod(X), crossprod(X, y))
beta2 <- coef(lm(Employed ~ ., data = longley))

print(cbind(Normal = beta1[, 1], LM = beta2))
print(max(abs(beta1[, 1] - beta2)))


# STEP 3: QR decomposition and conditioning
q <- qr(X)
beta3 <- qr.coef(q, y)

print(beta3)
print(kappa(X))
print(kappa(crossprod(X)))

Xr <- X
cols <- c("GNP.deflator", "GNP", "Unemployed",
          "Armed.Forces", "Population")

Xr[, cols] <- apply(Xr[, cols], 2, signif, 3)

beta4 <- qr.coef(qr(Xr), y)

print(cbind(Original = beta3, Rounded = beta4))


# STEP 4: PCA using eigen()
Z <- scale(state.x77)

e <- eigen(cov(Z))
var_exp <- e$values / sum(e$values)

print(e$values)
print(var_exp)
print(cumsum(var_exp))

loadings <- e$vectors
scores <- Z %*% loadings

pc <- prcomp(state.x77, scale. = TRUE)

print(all.equal(abs(loadings), abs(pc$rotation)))
print(all.equal(abs(scores), abs(pc$x)))

# Fix for figure margins too large
par(mfrow = c(1, 1), mar = c(4, 4, 2, 1))

plot(var_exp, type = "b",
     xlab = "Components",
     ylab = "Variance Explained")

biplot(pc)

par(mfrow = c(1, 1))


# STEP 5: Rank-2 approximation using SVD
s <- svd(Z)

Z2 <- s$u[, 1:2] %*%
  diag(s$d[1:2]) %*%
  t(s$v[, 1:2])

kept <- sum(s$d[1:2]^2) / sum(s$d^2)

print(s$d)
print(kept * 100)

print(sqrt(sum((Z - Z2)^2)) / sqrt(sum(Z^2)))
