input <- as.integer(readr::read_lines("example.txt"))
input <- as.integer(readr::read_lines("input.txt"))

mul <- function(x, method = head) {
  Reduce(
    \(x,y) as.integer(x) * as.integer(y),
    names(method(sort(table(input)), 3))
  )
}

mul(input, head)
mul(input, tail)
