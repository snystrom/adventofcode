parse <- \(x) strsplit(x, "")[[1]]

waypoints <- parse("roygbv")

# find char at position
pos <- function(x) {
  waypoints[x %% length(waypoints)]
}

# find position of char
#' char = char to find
#' cur = current position
dist_to_char <- function(char, cur) {
  chars <- c(tail(waypoints, -(cur %% length(waypoints))), waypoints)
  which(chars == char)[1]
}

#cur <- 1
#cur <- cur + dist_to_char("o", cur)
#dist_to_char("b", cur)
#dist_to_char("r", 1)



#program <- parse("obbv")
#program <- parse("roygbv")
program <- parse(readLines("input.txt"))

acc <- 0
cur <- 1
for (char in program) {
  #print(char)
  d <- dist_to_char(char, cur)
  cur <- cur + d
  acc <- acc + d
}
# part 1
print(acc)

# part 2
#program <- parse("vrvbvg")
#ans <- "rvvvbg"

#program <- parse("rybryb")
#ans <- "rrbbyy"

program <- parse(readLines("input.txt"))

cur <- 1
acc <- 0
remaining <- as.list(table(program))
new_program <- c()
for (i in seq_along(program)) {
  remaining <- remaining[remaining > 0]
  ds <- sapply(names(remaining), dist_to_char, cur)
  next_letter <- names(which.max(ds))
  next_d <- max(ds)
  remaining[[next_letter]] <- remaining[[next_letter]] - 1
  cur <- cur + next_d
  new_program <- c(new_program, next_letter)
  acc <- acc + next_d
}
print(acc)
#paste0(new_program, collapse = "")
