
# EXPERIMENT 14: Hadoop Streaming - Inverted Index
library(janeaustenr)
library(tm)

# STEP 1: Prepare books and input splits
b <- austen_books()
codes <- c("Sense & Sensibility"="SAS", "Pride & Prejudice"="PAP",
           "Mansfield Park"="MAP", "Emma"="EMM",
           "Northanger Abbey"="NOA", "Persuasion"="PER")

b$code <- codes[as.character(b$book)]
b$line <- ave(seq_len(nrow(b)), b$book, FUN=seq_along)
b <- b[nzchar(trimws(b$text)), ]

dir.create("exp14", showWarnings=FALSE)
writeLines(paste(b$code, b$line, b$text, sep="\t"),
           "exp14/input.txt")
writeLines(stopwords("english"), "exp14/stop.txt")

x <- readLines("exp14/input.txt")
size <- 1024^2
split_no <- (cumsum(nchar(x, type="bytes")+1)-1) %/% size + 1
files <- split(x, split_no)

for(i in seq_along(files))
  writeLines(files[[i]], paste0("exp14/split", i, ".txt"))

# STEP 2: Create mapper.R
mapper <- '
sw <- readLines(commandArgs(TRUE)[1])
x <- readLines("stdin", warn=FALSE)
for(z in x) {
 p <- strsplit(z, "\\t")[[1]]
 id <- paste0(p[1], ":", p[2])
 w <- strsplit(gsub("[^a-z]+", " ", tolower(p[3])), " +")[[1]]
 w <- unique(w[nchar(w)>=3 & !w %in% sw])
 if(length(w)) cat(paste(w, id, sep="\\t"), sep="\\n")
}
'
writeLines(mapper, "exp14/mapper.R")

# STEP 3: Create reducer.R
reducer <- '
x <- readLines("stdin", warn=FALSE)
if(length(x)) {
 p <- strsplit(x, "\\t")
 w <- vapply(p, `[`, "", 1)
 id <- vapply(p, `[`, "", 2)
 groups <- split(id, w)
 for(k in names(groups)) {
  v <- groups[[k]]
  tf <- table(sub(":.*", "", v))
  cat(k, length(tf), length(v),
      paste(names(tf), tf, sep="=", collapse=","),
      paste(v, collapse=" "), sep="\\t")
  cat("\\n")
 }
}
'
writeLines(reducer, "exp14/reducer.R")

# STEP 4: Run mapper on every split
r <- file.path(R.home("bin"), "Rscript")
for(i in seq_along(files)) {
  f <- paste0("exp14/split", i, ".txt")
  o <- paste0("exp14/map", i, ".txt")
  system2(r, c("exp14/mapper.R", "exp14/stop.txt"),
          stdin=f, stdout=o)
}

# STEP 5: Shuffle, sort and run reducer
m <- unlist(lapply(list.files("exp14", "^map", full.names=TRUE),
                   readLines))
m <- m[order(sub("\\t.*", "", m), method="radix")]
writeLines(m, "exp14/sorted.txt")

system2(r, "exp14/reducer.R", stdin="exp14/sorted.txt",
        stdout="exp14/index.txt")

# STEP 6: Search the inverted index
idx <- read.delim("exp14/index.txt", header=FALSE,
                  col.names=c("word","df","total","tf","postings"))

print(head(idx[order(-idx$total), ], 5))

lookup <- function(w)
  strsplit(idx$postings[idx$word==w], " ")[[1]]

print(idx[idx$word=="pride", ])
both <- intersect(lookup("elizabeth"), lookup("darcy"))
cat("Lines containing both words:", length(both), "\n")

# STEP 7: TF-IDF ranking
rank_books <- function(q) {
  score <- setNames(numeric(6), codes)
  for(w in strsplit(tolower(q), " ")[[1]]) {
    z <- idx[idx$word==w, ]
    if(nrow(z)) {
      tf <- strsplit(z$tf, ",")[[1]]
      for(a in tf) {
        p <- strsplit(a, "=")[[1]]
        score[p[1]] <- score[p[1]] +
          as.numeric(p[2]) * log(6/z$df)
      }
    }
  }
  sort(score, decreasing=TRUE)
}
print(rank_books("navy captain"))

# Hadoop cluster command
cat("hadoop jar hadoop-streaming.jar -files mapper.R,reducer.R,stop.txt",
    "-mapper 'Rscript mapper.R stop.txt' -reducer 'Rscript reducer.R'")
