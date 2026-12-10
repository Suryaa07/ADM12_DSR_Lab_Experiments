
# EXPERIMENT 11: Data Reading, Lists and S3 Class

library(readr)
library(repurrrsive)

dir.create("output", showWarnings = FALSE)


# STEP 1: Read different data files

fwf <- read.fwf(readr_example("fwf-sample.txt"),
                widths = c(20, 10, 12),
                col.names = c("name", "state", "code"))

epa <- read.fwf(readr_example("epa78.txt"),
                widths = c(37, 2, 4, 3, 6, 3, 5, 3, 5, 3, -8, 21, 8))

f <- readr_example("challenge.csv")

bad <- suppressWarnings(read_csv(f))
good <- read_csv(f, col_types = cols(
  x = col_double(), y = col_date()))

ch <- read.table(f, sep = ",", skip = 1,
                 col.names = c("x", "y"), na.strings = "NA",
                 colClasses = c("numeric", "Date"))

log <- readLines(readr_example("example.log"))


# STEP 2: Flatten nested lists

num <- function(x) as.numeric(gsub(",", "", 
                                   replace(x, x %in% c("unknown", "n/a", "none", ""), NA)))

field <- function(x, n)
  vapply(x, function(p) p[[n]], character(1))

people <- data.frame(
  name = field(sw_people, "name"),
  height = num(field(sw_people, "height")),
  mass = num(field(sw_people, "mass")),
  homeworld = field(sw_people, "homeworld"),
  gender = field(sw_people, "gender")
)

planets <- do.call(rbind, lapply(sw_planets, function(p)
  data.frame(planet = p$name, url = p$url,
             climate = p$climate,
             population = num(p$population))))

people$bmi <- round(mapply(function(h, m)
  if (is.na(h) || is.na(m)) NA else m/(h/100)^2,
  people$height, people$mass), 1)


# STEP 3: Merge, summarise and reshape

sw <- merge(people, planets,
            by.x = "homeworld", by.y = "url", all.x = TRUE)

print(aggregate(cbind(height, mass) ~ gender,
                sw, mean))

print(lapply(split(sw, sw$planet),
             function(d) d[which.max(d$height),
                           c("name", "height")]))

long <- reshape(people[1:3, c("name", "height", "mass", "bmi")],
                direction = "long", varying = 2:4,
                v.names = "value", timevar = "measure",
                times = c("height", "mass", "bmi"))

wide <- reshape(long, direction = "wide",
                idvar = "name", timevar = "measure")


# STEP 4: S3 class dqreport

new_dqreport <- function(x)
  structure(x, class = "dqreport")

validate <- function(x) {
  stopifnot(all(c("dataset", "columns") %in% names(x)))
  x
}

dq <- function(x, ...) UseMethod("dq")

dq.default <- function(x, ...)
  stop("Data frame required")

dq.data.frame <- function(x, ...) {
  cols <- data.frame(
    column = names(x),
    type = sapply(x, function(v) class(v)[1]),
    missing = sapply(x, function(v) sum(is.na(v))),
    unique = sapply(x, function(v) length(unique(v)))
  )
  validate(new_dqreport(list(
    dataset = deparse(substitute(x)),
    columns = cols
  )))
}

print.dqreport <- function(x, ...)
  print(x$columns)

summary.dqreport <- function(object, ...)
  summary(object$columns)

plot.dqreport <- function(x, ...)
  barplot(x$columns$missing,
          names.arg = x$columns$column, las = 2)

data_list <- list(fwf, epa, ch, people, planets, sw)
reports <- lapply(data_list, dq)

print(reports[[6]])
summary(reports[[6]])
plot(reports[[6]])


# STEP 5: Compare CSV and RDS

write.csv(sw, "output/data.csv", row.names = FALSE)
saveRDS(sw, "output/data.rds")

print(file.size(c("output/data.csv", "output/data.rds")))

csv <- read.csv("output/data.csv")
rds <- readRDS("output/data.rds")

saveRDS(reports, "output/reports.rds")
again <- readRDS("output/reports.rds")

print(class(again[[1]]))
