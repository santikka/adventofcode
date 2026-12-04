# Data
barcodes <- readLines("2026/inputs/day04_input.txt") |>
  strsplit(split = "", fixed = TRUE)

# Part 1
min_instructions <- function(barcodes) {
  total <- 0L
  for (barcode in barcodes) {
    valid <- which(barcode != "?")
    if (length(valid) == 0L) {
      total <- total + 1L
      next
    }
    barcode_u <- unique(barcode[valid])
    if (length(barcode_u) == 1L) {
      total <- total + 1L
      next
    }
    n <- length(barcode)
    groups <- lapply(barcode_u, \(x) which(barcode == x))
    for (i in seq(2, n)) {
      repeats <- lapply(groups, \(x) unique(x %% i))
      counts <- table(unlist(repeats))
      if (all(counts == 1L)) {
        total <- total + i
        break
      }
    }
  }
  total
}

result1 <- min_instructions(barcodes)
result1

# Part 2
result2 <- min_instructions(list(unlist(barcodes)))
result2
