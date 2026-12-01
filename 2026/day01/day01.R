input <- as.integer(readr::read_lines("example.txt"))
input <- as.integer(readr::read_lines("input.txt"))

mul <- function(x, method = head) {
  Reduce(
    `*`,
    as.integer(names(method(sort(table(input)), 3)))
  )
}

mul(input, head)
mul(input, tail)
