library(magrittr)
library(purrr)

raw <- readLines("example.txt")
raw <- readLines("input.txt")

x <- raw %>%
  map(~{strsplit(.x, ",") %>% .[[1]]}) %>%
  map(as.numeric)
mat <- matrix(unlist(x), ncol = length(x[[1]]), byrow = TRUE)

dm <- dist(mat, method = "manhattan")

dmm <- as.matrix(dm)
x <- which(dmm == max(dm), arr.ind = T)[1,]

area <- function(a, b) {
  (abs(a[1] - b[1]) + 1) * (abs(a[2] - b[2]) + 1)
}

a <- mat[x[1],]
b <- mat[x[2],]
area(a,b)

as.matrix(dm)[which()]
which(as.matrix(dm) == max(dm), arr.ind = T)

dm[c(11,17)]
mat[11]
mat[17]
which(max(dm))
