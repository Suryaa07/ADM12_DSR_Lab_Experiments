
# EXPERIMENT 13: MapReduce, Combiners and Partitioners

library(nycflights13)

# STEP 1: Map phase - divide data into 6 splits

wx <- weather[, c("origin", "month", "temp")]
splits <- split(wx, cut(seq(nrow(wx)), 6))

mapper <- function(d) {
  d <- d[!is.na(d$temp), ]
  data.frame(key = paste(d$origin, d$month, sep = "-"),
             value = d$temp)
}

mapped <- lapply(splits, mapper)


# STEP 2: Shuffle, sort and reduce

pairs <- do.call(rbind, mapped)
pairs <- pairs[order(pairs$key), ]
groups <- split(pairs$value, pairs$key)

reduce <- function(x) c(
  Max = Reduce(max, x),
  Min = Reduce(min, x),
  Mean = Reduce(`+`, x) / length(x)
)

result <- t(sapply(groups, reduce))
print(head(result))


# STEP 3: Combiner - compare wrong and correct methods

avg <- function(d)
  tapply(d$value, d$key, mean)

sum_count <- function(d) {
  s <- tapply(d$value, d$key, sum)
  n <- tapply(d$value, d$key, length)
  data.frame(key = names(s), sum = s, count = n)
}

wrong <- do.call(rbind, lapply(mapped, function(d)
  data.frame(key = names(avg(d)), value = avg(d))))

correct <- do.call(rbind, lapply(mapped, sum_count))

wrong_mean <- tapply(wrong$value, wrong$key, mean)
right_mean <- tapply(correct$sum, correct$key, sum) /
  tapply(correct$count, correct$key, sum)

print(head(data.frame(wrong_mean, right_mean)))


# STEP 4: In-mapper combining

im <- do.call(rbind, lapply(mapped, function(d) {
  s <- tapply(d$value, d$key, sum)
  n <- tapply(d$value, d$key, length)
  data.frame(key = names(s), sum = s, count = n)
}))

print(data.frame(
  Method = c("No combiner", "Combiner", "In-mapper"),
  Pairs = c(nrow(pairs), nrow(correct), nrow(im))
))


# STEP 5: Hash partitioner and load balancing

fl <- flights$dest
counts <- sort(table(fl), decreasing = TRUE)

hash <- function(k) sum(utf8ToInt(k) * 31^(seq_len(nchar(k))-1))

partition <- function(keys, R)
  sapply(keys, hash) %% R + 1

load <- function(counts, R) {
  x <- tapply(as.numeric(counts),
              factor(partition(names(counts), R), levels = 1:R), sum)
  replace(x, is.na(x), 0)
}

print(head(counts, 5))
print(load(counts, 3))

# Key salting for busiest destinations

hot <- names(counts)[1:10]
salted <- ifelse(names(counts) %in% hot,
                 paste0(names(counts), "#", seq_along(counts) %% 20 + 1),
                 names(counts))

salt_counts <- table(rep(salted, as.numeric(counts)))

print(load(counts, 20))
print(load(salt_counts, 20))
