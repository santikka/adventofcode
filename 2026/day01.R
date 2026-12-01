# Data
ids <- readLines("2026/inputs/day01_input.txt") |>
  as.integer()
tab <- tabulate(ids)
tab[tab == 0] <- NA

# Part 1
top_three <- order(tab, decreasing = TRUE)[1:3]
result1 <- prod(top_three)
result1

# Part 2
bottom_three <- order(tab)[1:3]
result2 <- prod(bottom_three)
result2
