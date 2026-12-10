
# EXPERIMENT 12: MLE, Distribution Fitting and Tests

library(MASS)
library(fitdistrplus)
library(boot)


# STEP 1: Poisson distribution

x <- discoveries
lam <- mean(x)
k <- 0:max(x)

obs <- table(factor(x, levels = k))
exp <- length(x) * dpois(k, lam)

print(rbind(Observed = obs, Expected = round(exp, 1)))

print(ppois(6, lam, lower.tail = FALSE))
print(dpois(0, lam))
print(qpois(0.9, lam))

set.seed(12)
print(mean(rpois(1000, lam)))

ob <- table(cut(x, c(-0.5, 0.5, 1.5, 2.5,
                     3.5, 4.5, Inf)))
pr <- c(diff(ppois(-1:4, lam)),
        1 - ppois(4, lam))

chi <- sum((ob - 100 * pr)^2 / (100 * pr))
print(c(Chi_square = chi, p_value = pchisq(chi, 4,
                                           lower.tail = FALSE)))

barplot(rbind(obs, exp), beside = TRUE)


# STEP 2: Gamma distribution using MLE

data(groundbeef, package = "fitdistrplus")
s <- groundbeef$serving

nll <- function(p)
  -sum(dgamma(s, shape = p[1], rate = p[2], log = TRUE))

st <- c(mean(s)^2 / var(s), mean(s) / var(s))

fit <- optim(st, nll, method = "L-BFGS-B",
             lower = c(0.000001, 0.000001),
             hessian = TRUE)

print(fit$par)
print(sqrt(diag(solve(fit$hessian))))

print(fitdistr(s, "gamma"))


# STEP 3: Compare distributions

g <- fitdist(s, "gamma")
w <- fitdist(s, "weibull")
l <- fitdist(s, "lnorm")

fits <- list(g, w, l)

print(gofstat(fits,
              fitnames = c("Gamma", "Weibull", "Lognormal")))

denscomp(fits)
qqcomp(fits)


# STEP 4: Bootstrap confidence interval

set.seed(12)

b <- boot(s, function(d, i) median(d[i]), R = 2000)

print(boot.ci(b, type = c("perc", "bca")))


# STEP 5: ANOVA and statistical tests

fit <- aov(weight ~ feed, data = chickwts)

print(summary(fit))
print(TukeyHSD(fit))

print(shapiro.test(residuals(fit)))
print(bartlett.test(weight ~ feed, data = chickwts))
print(kruskal.test(weight ~ feed, data = chickwts))

boxplot(weight ~ feed, data = chickwts)
