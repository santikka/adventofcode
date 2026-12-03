# Data
forest <- readLines("2026/inputs/day03_input.txt") |>
  strsplit(split = "") |>
  do.call(what = "rbind")
forest <- forest == "#"
trees <- which(forest, arr.ind = TRUE, useNames = FALSE)

# Part 1
find_squares <- function(forest, trees) {
  squares <- 0L
  n <- nrow(trees)
  d <- nrow(forest)
  for (i in seq_len(n)) {
    row <- trees[i, 1]
    col <- trees[i, 2]
    for (j in seq_len(d)) {
      if (row + j > d || col + j > d) break
      if (forest[row + j, col + j]) {
        squares <- squares + 1L * (forest[row + j, col] && forest[row, col + j])
      }
    }
  }
  squares
}

result1 <- find_squares(forest, trees)
result1

# Part 2
find_rotated_squares <- function(forest, trees) {
  squares <- 0L
  n <- nrow(trees)
  d <- nrow(forest)
  for (i in seq_len(n - 1)) {
    row_a <- trees[i, 1]
    col_a <- trees[i, 2]
    for (j in seq(i + 1, n)) {
      row_c <- trees[j, 1]
      col_c <- trees[j, 2]
      if (row_c < row_a || col_c <= col_a) next
      row_delta <- row_c - row_a
      col_delta <- col_c - col_a
      if ((row_delta %% 2L) != (col_delta %% 2L)) next
      row_b <- (row_a + row_c + col_delta) %/% 2L
      col_b <- (col_a + col_c - row_delta) %/% 2L
      if (row_b < 1 || row_b > d || col_b < 1 || col_b > d) next
      row_d <- (row_a + row_c - col_delta) %/% 2L
      col_d <- (col_a + col_c + row_delta) %/% 2L
      if (row_d < 1 || row_d > d || col_d < 1 || col_d > d) next
      squares <- squares + 1L * (forest[row_b, col_b] * forest[row_d, col_d])
    }
  }
  squares
}

result2 <- find_rotated_squares(forest, trees)
result2
