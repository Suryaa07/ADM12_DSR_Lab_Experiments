
# EXPERIMENT 16: Relational Algebra using MapReduce
library(babynames)

bn <- as.data.frame(babynames)
R <- bn[bn$year == 1990, c("name","sex","n")]
S <- bn[bn$year == 2015, c("name","sex","n")]

# MapReduce function
mr <- function(data, mapper, reducer=NULL) {
  p <- mapper(data)
  if (is.null(reducer)) return(p)
  g <- split(p$value, p$key)
  unlist(Map(reducer, names(g), g))
}

# 1. Selection: names with count > 5000
sel <- mr(R, function(d) {
  x <- d[d$n > 5000, ]
  data.frame(key=x$name, value=x$n)
})
print(head(sel))

# 2. Projection: distinct names
proj <- mr(R, function(d)
  data.frame(key=d$name, value=d$name),
  function(k,v) k)
cat("Distinct names:", length(proj), "\n")

# 3. Union and intersection
data <- list(R=R, S=S)

mapper <- function(d)
  data.frame(key=c(d$R$name,d$S$name),
             value=c(rep("R",nrow(d$R)),rep("S",nrow(d$S))))

uni <- mr(data, mapper, function(k,v) k)

inter <- mr(data, mapper, function(k,v)
  if (all(c("R","S") %in% v)) k else NULL)

# 4. Difference: names in 1990 but not 2015
diff <- mr(data, mapper, function(k,v)
  if (all(v=="R")) k else NULL)

# 5. Verify with base R
cat("Selection:", nrow(sel)==sum(R$n>5000), "\n")
cat("Projection:", setequal(proj,unique(R$name)), "\n")
cat("Union:", setequal(uni,union(R$name,S$name)), "\n")
cat("Intersection:", setequal(inter,intersect(R$name,S$name)), "\n")
cat("Difference:", setequal(diff,setdiff(R$name,S$name)), "\n")

cat("Union:",length(uni),
    "Intersection:",length(inter),
    "Difference:",length(diff),"\n")

