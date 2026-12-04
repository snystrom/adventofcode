library(magrittr)
library(igraph)
input <- readLines("example.txt") %>%
input <- readLines("example2.txt") %>%
input <- readLines("input.txt") %>%
  strsplit(x = ., "")
nr <- length(input)
mat <- matrix(data = unlist(input), nrow = nr, byrow = TRUE)

trees <- which(mat == "#", arr.ind = TRUE)

apply(trees, MARGIN = 1, FUN = \(x) {
  x <- unname(x)
  list(c(x[[1]], x[[2]]))
})

dft <- data.frame(trees)
trees <- unname(split(dft, rownames(dft))) %>%
  purrr::map(~{c(.x$row, .x$col)})

ident <- function(collection, x) {
  purrr::map_lgl(collection, ~{identical(.x, x)})
}

same_row <- function(collection, i) {
  collection[purrr::map_lgl(collection, ~{.x[[1]] == i})]
}

same_col <- function(collection, j) {
  collection[purrr::map_lgl(collection, ~{.x[[2]] == j})]
}

dt <- function(x, collection) {
  purrr::map_int(collection, ~{
    c(.x[1] - x[1]) + c(.x[2] - x[2])
  })
}

filter_other_trees <- function(trees, tree) {
  # not self
  other_trees <- trees[-ident(trees, tree)]
  # after current col
  sr <- same_row(other_trees, tree[1]) %>%
    purrr::keep(., ~{.x[2] > tree[2]})
  # after current row
  sc <- same_col(other_trees, tree[1]) %>%
    purrr::keep(., ~{.x[1] > tree[1]})

  c(sr, sc)
}

diag_scan <- function(mat, i, j) {
  anchor <- c(i,j)
  nr <- nrow(mat)
  nc <- ncol(mat)

  tree_candidates <- list()
  nsq <- 0
  while (i < nr && j < nc) {
    i <- i+1
    j <- j+1

    if (mat[i,j] == "#") {
      tree_candidates <- c(tree_candidates, list(c(i,j)))
    }

  }

  for (tree in tree_candidates) {
    dx <- tree[2] - anchor[2]
    dy <- tree[1] - anchor[1]

    ur <- c(anchor[1], anchor[2] + dx)
    bl <- c(anchor[1] + dy, anchor[2])
    if (mat[ur[1], ur[2]] == "#" && mat[bl[1], bl[2]] == "#") {
      nsq <- nsq + 1
    }
  }
  nsq
}

nsq <- 0
for (i in seq_along(trees)) {
  tree <- trees[[i]]
  nsq <- nsq + diag_scan(mat, tree[1], tree[2])
}
nsq

nsq <- 0

# Part2

input <- readLines("part2_example.txt") %>%
#input <- readLines("input.txt") %>%
  strsplit(x = ., "")
nr <- length(input)
mat <- matrix(data = unlist(input), nrow = nr, byrow = TRUE)
