# Data
buttons <- scan("2026/inputs/day05_input.txt", what = character(0))

make_operations <- function(buttons) {
  n <- length(buttons)
  ops <- vector("list", n)
  for (i in seq_len(n)) {
    b <- buttons[i]
    if (b == "[oct]") {
      ops[[i]] <- \(x) as.integer(as.character(as.octmode(x)))
    }
    if (b == "[bksp]") {
      ops[[i]] <- \(x) x %/% 10L
    }
    first <- substr(b, 2, 2)
    second <- substr(b, 3, 3)
    if (first == "*") {
      y <- as.integer(second)
      ops[[i]] <- local({
        y <- y
        \(x) x * y
      })
    }
    if (first == "/") {
      y <- as.integer(second)
      ops[[i]] <- local({
        y <- y
        \(x) x %/% y
      })
    }
    if (second == "-") {
      y <- first
      z <- substr(b, 5, 5)
      ops[[i]] <- local({
        y <- y
        z <- z
        function(x) {
          as.integer(gsub(y, z, x, fixed = TRUE))
        }
      })
    }
    if (substr(b, 3, 3) == "]") {
      ops[[i]] <- local({
        y <- as.integer(first)
        \(x) 10L * x + y
      })
    }
  }
  ops
}

operations <- make_operations(buttons)

# Part 1
reachable <- function(operations, max_iter) {
  visited <- logical(10^max_iter)
  reach <- logical(10^max_iter)
  reach[1] <- TRUE
  for (i in 1:max_iter) {
    idx <- which(reach)
    idx <- idx[!visited[idx]]
    for (j in idx) {
      visited[j] <- TRUE
      for (k in seq_along(operations)) {
        result <- operations[[k]](j - 1L)
        reach[result + 1L] <- TRUE
      }
    }
  }
  sum(which(reach) - 1L)
}

result1 <- reachable(operations, 3)
result1

# Part 2
reachable_all <- function(operations) {
  visited <- logical(1e4)
  reach <- logical(1e4)
  reach[1] <- TRUE
  any_new <- TRUE
  while (any_new) {
    any_new <- FALSE
    idx <- which(reach)
    idx <- idx[!visited[idx]]
    for (j in idx) {
      visited[j] <- TRUE
      for (k in seq_along(operations)) {
        result <- operations[[k]](j - 1L)
        if (result < 1e4) {
          if (!reach[result + 1L]) {
            any_new <- TRUE
          }
          reach[result + 1] <- TRUE
        }
      }
    }
  }
  sum(which(reach) - 1L)
}

result2 <- reachable_all(operations)
result2
