
# EXPERIMENT 9: Ordered and Unordered Factors

library(ggplot2)
library(MASS)
library(nnet)

# STEP 1: Factor management
dm <- as.data.frame(diamonds)

for (v in c("cut", "color", "clarity"))
  print(levels(dm[[v]]))

cut_u <- relevel(factor(dm$cut, ordered = FALSE), "Ideal")

clarity3 <- dm$clarity
levels(clarity3) <- list(
  Low = c("I1", "SI2", "SI1"),
  Mid = c("VS2", "VS1"),
  High = c("VVS2", "VVS1", "IF")
)

carat_band <- cut(dm$carat, c(0, 0.5, 1, 1.5, 2, Inf),
                  right = FALSE)

print(table(clarity3))
print(tapply(dm$price, list(dm$cut, carat_band), median))


# STEP 2: Model matrix
lv <- data.frame(cut = ordered(levels(dm$cut)))

for (s in c("contr.poly", "contr.treatment", "contr.sum"))
  print(model.matrix(~ cut, lv,
                     contrasts.arg = if (s == "contr.poly") NULL else list(cut = s)))


# STEP 3: Regression models
f <- log(price) ~ log(carat) + cut + color + clarity
schemes <- c("contr.poly", "contr.treatment", "contr.sum")

fits <- lapply(schemes, function(s)
  lm(f, dm, contrasts = list(cut = s, color = s, clarity = s)))

lapply(fits, coef)
sapply(fits, function(m) summary(m)$r.squared)
print(all.equal(fitted(fits[[1]]), fitted(fits[[2]])))
print(all.equal(fitted(fits[[2]]), fitted(fits[[3]])))


# STEP 4: Ordinal and multinomial models
p <- polr(Sat ~ Infl + Type + Cont, weights = Freq,
          data = housing, Hess = TRUE)

print(exp(cbind(OR = coef(p), confint(p))))

nd <- expand.grid(Infl = levels(housing$Infl),
                  Type = "Tower", Cont = "High")
print(predict(p, nd, type = "probs"))

n <- multinom(Sat ~ Infl + Type + Cont, weights = Freq,
              data = housing, trace = FALSE)

print(AIC(p, n))

lr <- deviance(p) - deviance(n)
df <- attr(logLik(n), "df") - attr(logLik(p), "df")
print(c(Chi_square = lr, DF = df,
        P_value = pchisq(lr, df, lower.tail = FALSE)))


# STEP 5: Factor pitfalls
x <- factor(mtcars$cyl)

print(as.numeric(x)[1:6])
print(as.numeric(as.character(x))[1:6])

sub <- subset(dm, cut %in% c("Ideal", "Premium"))
print(table(sub$cut))
print(table(droplevels(sub$cut)))
