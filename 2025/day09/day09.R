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

# Part 2
dmm
for (x in dm) {
  print(which(dmm == x, arr.ind = TRUE)[1,])
}
mat

fill_gap <- function(x,y) {
  if (x[2] == y[2]) {
    i <- seq(x[1], y[1])
    j <- x[2]

    # better way to zip??
    m <- map(i, ~{c(.x,j)}) %>%
      unlist() %>%
      matrix(ncol = 2, byrow = TRUE)
  } else if (x[1] == y[1]) {
    i <- x[1]
    j <- seq(x[2], y[2])
    m <- map(j, ~{c(i,.x)}) %>%
      unlist() %>%
      matrix(ncol = 2, byrow = TRUE)
  } else {
    stop("oops")
  }
  return(m)
}

fill_between_coords <- function(x) {
  y <- tail(x, -1)
  y <- c(y, x[1])
  map2(x, y, fill_gap) %>%
    do.call(rbind, .) %>%
    unique
}
perimiter_mat <- fill_between_coords(x)
perimiter_coords <- flatten(apply(perimiter_mat, 1, list))
green_coords <- perimiter_coords %>%
  .[!(. %in% x)]

perimiter_mat <- fill_between_coords(x)
perimiter_coords <- flatten(apply(perimiter_mat, 1, list))
green_coords <- perimiter_coords %>%
  .[!(. %in% x)]

####
# debug viz
grid <- rep(".", 11*11) %>%
  matrix(nrow = 11, byrow = T)

walk(x, ~{grid[.x[1], .x[2]] <<- "#"})
t(grid)

walk(green_coords, ~{grid[.x[1], .x[2]] <<- "X"})
t(grid)
###
all(x %in% greens)

fill_gap(mat[1,], mat[2,])
x
