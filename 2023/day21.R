# Data
data <- readLines("2023/inputs/day21_input.txt") |>
  strsplit(split = "") |>
  do.call(what = "rbind")

data <- c(
  "...........",
  ".....###.#.",
  ".###.##..#.",
  "..#.#...#..",
  "....#.#....",
  ".##..S####.",
  ".##..#...#.",
  ".......##..",
  ".##.#.####.",
  ".##..##.##.",
  "..........."
) |>
  strsplit(split = "") |>
  do.call(what = "rbind")

# Part 1
reachable <- function(map, steps) {
  start <- which(map == "S", arr.ind = TRUE)
  moves <- matrix(c(-1L, 1L, 0L, 0L, 0L, 0L, -1L, 1L), ncol = 2L)
  n <- nrow(map)
  marked <- array(FALSE, dim = c(n, n, steps))
  queue <- vector(mode = "list", length = n * n * steps)
  queue[[1]] <- list(row = start[1], col = start[2], len = 0L)
  push_idx <- 2L
  pop_idx <- 0L
  count <- 0L
  while (pop_idx < push_idx - 1L) {
    pop_idx <- pop_idx + 1L
    node <- queue[[pop_idx]]
    len <- node$len
    row <- node$row
    col <- node$col
    if (len == steps) {
      next
    }
    len <- len + 1
    for (i in 1:4) {
      row <- node$row + moves[i, 1L]
      col <- node$col + moves[i, 2L]
      if (map[row, col] == "#" || marked[row, col, len]) {
        next
      }
      marked[row, col, len] <- TRUE
      queue[[push_idx]] <- list(row = row, col = col, len = len)
      push_idx <- push_idx + 1L
    }
  }
  sum(marked[, , steps])
}

result1 <- reachable(data, steps = 64)
result1
