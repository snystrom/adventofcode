library(magrittr)
library(purrr)

raw <- readLines("example.txt")
raw <- readLines("input.txt")

x <- raw %>%
  map(~{strsplit(.x, "") %>% .[[1]]})
mat <- matrix(unlist(x), ncol = length(x[[1]]), byrow = TRUE)

i <- which(mat == "S", arr.ind = TRUE)

teleporter <- R6::R6Class("teleporter", public = list(
  initialize = function(x) {
    self$mat <- x
    start <- which(mat == "S", arr.ind = TRUE)
    self$i <- start[1]
    self$j <- start[2]
    #self$move(self$i + 1, self$j)
    #self$set(self$i, self$j, "|")
    return(invisible(self))
  },
  get = function(i,j) {
    if (i > nrow(self$mat)) {
      return(NULL)
    }

    if (j > ncol(self$mat)) {
      return(NULL)
    }
    self$mat[i, j]
  },
  set = function(i, j, x) {
    if (i > nrow(self$mat)) {
      return(invisible(self))
    }
    if (j > ncol(self$mat)) {
      return(invisible(self))
    }
    self$mat[i,j] <- x
    return(invisible(self))
  },
  move = function(i, j) {
    if (i > nrow(self$mat)) {
      stop("oob max rows")
    }
    if (j > ncol(self$mat)) {
      stop("oob max cols")
    }
    if (i < nrow(self$mat)) {
      stop("oob min rows")
    }
    if (j < ncol(self$mat)) {
      stop("oob min cols")
    }
    self$i <- i
    self$j <- j
    return(invisible(self))
  },
  cur = function() {
    self$get(self$i, self$j)
  },
  next_beam_pos = function() {
    # check next forward position
    n <- c(self$i + 1, self$j)
    nv <- self$get(n[1], n[2])

    if (nv == ".") {
      return(n)
    }

    if (nv == "^") {
      l <- n
      r <- n
      # check left & right splitter positions
      l[2] <- n[2] - 1
      r[2] <- n[2] + 1

      if (self$get(l) == "|") {
        if (self$get(r) != "|")
      }

    }

  },
  follow_beam = function(i) {


  },
  mat = NULL,
  i = NULL,
  j = NULL
))



tp <- teleporter$new(mat)

which(mat == "^", arr.ind = TRUE)

splitter_loc <- which(mat == "^", arr.ind = TRUE) %>%
  .[order(.[,1]),]

first_splitter <- splitter_loc[1,]
splitter_loc[,1] == max(splitter_loc[,1])
last_splitters <- splitter_loc[splitter_loc[,1] == max(splitter_loc[,1]),]

visitList <- R6::R6Class(public = list(
  initialize = function(x) {
    self$orig <- x
    self$unvisited <- x
    self$visited <- list()
    self$final_visited <- list()
    return(invisible(self))
  },
  is_visited = function(i,j) {
    list(c(i,j)) %in% self$final_visited
  },
  visit = function(i, j) {
    if (self$is_visited(i,j)) {
      # silently skip
      return(invisible(self))
    }
    self$visited <- c(self$visited, list(c(i,j)))
    return(invisible(self))
  },
  abandon = function() {
    self$visited <- list()
    return(invisible(self))
  },
  commit = function() {
    self$final_visited <- unique(c(self$final_visited, self$visited))
    return(invisible(self))
  },
  n_splits = function() {
    length(self$final_visited) + 1
  },
  orig = NULL,
  visited = NULL,
  final_visited = NULL,
  unvisited = NULL
))

`%|||%` <- function(x, y) {
  if (is_empty(x)) {
    return(y)
  }
  x
}

# bottom left splitter...
x <- c(15,2)
N <- 0 # total splits
visits <- visitList$new(splitter_loc)
visits$visit(first_splitter[1], first_splitter[2])
visits$commit()
data.frame(last_splitters) %>%
  split(1:nrow(.)) %>%
  map(~{
    i <- .x$row
    j <- .x$col
    visits$visit(i,j)

    print('next...')
    print(.x)
    # number splits encountered
    n_local <- 0
    while (TRUE) {

      next_r_i <- splitter_loc[which(splitter_loc[,2] == (j + 1)),, drop = FALSE]
      next_l_i <- splitter_loc[which(splitter_loc[,2] == (j - 1)),, drop = FALSE]

                                        # We move right unless we have to go left
      # OLD
      next_i <- next_r_i %|||% next_l_i
      # consider both but pick closest to current row on the right
      if (!is_empty(next_r_i) && !is_empty(next_l_i)) {
        next_i <- rbind(next_r_i, next_l_i)
      }

      # bleh the max() below will error if the only viable next is below
      if (!any(next_i[,1] < i)) {
        visits$abandon()
        break
      }

      #zz <- next_i
      #zz <- zz[2,]
      #zz[2] <- 4
      #ns <- rbind(next_splitter, zz)
      #ns[ns[,2] == min(ns[,2])]
      next_i[,1] == max(next_i[next_i < i])
      row_candidates <- next_i[next_i[,1] == max(next_i[,1][next_i[,1] < i]), , drop = FALSE]
      next_splitter <- row_candidates[row_candidates[,2] == min(row_candidates[,2])]

      if (is_empty(next_splitter)) {
        visits$abandon()
        break
      }

      # HACK
      next_i <- next_i[,1]

      if (is_empty(next_i)) {
        visits$abandon()
        break
      }

#      next_i <- max(next_i[next_i < i])
#
#                                        #next_candidates <- splitter_loc[next_i,]
#      next_j_candidates <- splitter_loc[splitter_loc[,1] == next_i & splitter_loc[,2] < i,][,2]

#      if (is_empty(next_j_candidates)) {
#        visits$abandon()
#        break
#      }

                                        # TODO: next splitter that is first one < prev i
#      next_j <- min(next_j_candidates[next_j_candidates < i])
#
#      next_splitter <- c(next_i, next_j)

                                        # If we're moving next, visit the current step too (we don't double count)
                                        # this prevents counting initial splitters that don't fork
      visits$visit(i, j)
      visits$visit(next_splitter[1], next_splitter[2])

      if (visits$is_visited(next_splitter[1], next_splitter[2])) {
        visits$commit()
        print('done (early)')
        break
      }

      next_splitter[1] == first_splitter[1]
      next_splitter[2] == first_splitter[2]
      if (next_splitter[1] == first_splitter[1] && next_splitter[2] == first_splitter[2]) {
        print('done')
        visits$commit()
        break
      }

      if (identical(next_splitter, c(i,j))) {
        visits$abandon()
        break
      }
      i <- next_splitter[1]
      j <- next_splitter[2]
      print(next_splitter)
    }
  })
# 699 - TOO LOW
visits$n_splits()



###########

apply(splitter_loc, 1, function(x){
  x[2]
}, simplify = FALSE)


mat[i[1],i[2] + 1] <- "|"

splitter_loc <- which(mat == "^", arr.ind = TRUE) %>%
  .[order(.[,1]),]

beam_loc <- splitter_loc
l_beam_loc <- splitter_loc
r_beam_loc <- splitter_loc
l_beam_loc[,1] <- beam_loc[,1] - 1
r_beam_loc[,1] <- beam_loc[,1] + 1
beam_loc <- rbind(l_beam_loc, r_beam_loc)

c(splitter_loc[,1] - 1,
  splitter_loc[,2] - 1)

mm <- mat
mm[beam_loc] <- "|"
