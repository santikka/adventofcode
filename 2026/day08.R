# Data
password_data <- readLines("2026/inputs/day08_input.txt")
seed <- substr(password_data[1], 7, nchar(password_data[1]))
start <- as.integer(substr(password_data[2], 17, nchar(password_data[2])))
len <- as.integer(substr(password_data[3], 18, nchar(password_data[3])))

# Part 1
str_rev <- function(s) intToUtf8(rev(utf8ToInt(s)))

generate_password <- function(seed, start, len) {
  total <- start + len
  pw <- seed
  idx <- 1L
  while (nchar(pw) < total) {
    pw <- paste0(pw, str_rev(substr(pw, idx, 2L * idx - 1L)))
    idx <- idx + 1L
  }
  substr(pw, start, start + len - 1L)
}

result1 <- generate_password(seed, start, len)
result1

# Part 2
find_min_iter <- function(pos, s) {
  if (pos <= s) return(0L)
  ceiling(0.5 * (-1 + sqrt(8 * pos - 8 * s + 1)))
}

get_char_at <- function(pos, lhs, rhs, seed, s) {
  if (pos <= s) {
    return(substr(seed, pos, pos))
  }
  n <- find_min_iter(lhs, s)
  if (pos <= lhs) {
    return(get_char_at(pos, lhs - n, n, seed, s))
  }
  new_pos <- n + (rhs - pos + lhs + 1)
  k <- find_min_iter(new_pos, s)
  return(get_char_at(new_pos, s + (k * (k - 1)) %/% 2L, k, seed, s))
}

offset <- 1e14
target_len <- offset + start + len
seed_len <- nchar(seed)
rhs <- find_min_iter(target_len, seed_len)
lhs <- seed_len + (rhs * (rhs - 1)) %/% 2L
pw_idx <- offset + start + 0:(len - 1)
pw_chars <- vapply(
  pw_idx,
  get_char_at,
  character(1L),
  lhs = lhs,
  rhs = rhs,
  seed = seed,
  s = seed_len
)

result2 <- paste0(pw_chars, collapse = "")
result2
