# Data
instr_text <- readLines("2026/inputs/day07_input.txt")

tmp <- instr_text[grepl("is at", instr_text, fixed = TRUE)]
reg <- gregexec("([A-Z]+) is at ([0-9]+),([0-9]+)", tmp, perl = TRUE)
exact <- regmatches(tmp, reg) |>
  lapply(
    function(x) {
      list(
        loc = x[2, ],
        input = NULL,
        pos = as.integer(x[3:4, ])
      )
    }
  )

tmp <- instr_text[grepl("from", instr_text, fixed = TRUE)]
reg <- gregexec("([A-Z]+) is ([-+]{1}[0-9]+),([-+]{1}[0-9]+) from ([A-Z]+)", tmp, perl = TRUE)
offset <- regmatches(tmp, reg) |>
  lapply(
    function(x) {
      list(
        loc = x[2, ],
        input = x[5, ],
        offset = as.integer(x[3:4, ])
      )
    }
  )

tmp <- instr_text[grepl("between", instr_text, fixed = TRUE)]
reg <- gregexec("([A-Z]+) is between ([A-Z]+) and ([A-Z]+)", tmp, perl = TRUE)
between <- regmatches(tmp, reg) |>
  lapply(
    function(x) {
      list(
        loc = x[2, ],
        input = x[3:4, ]
      )
    }
  )

instr <- c(exact, offset, between)

linear_system <- function(instr) {
  locs <- unique(c(
    vapply(instr, `[[`, character(1L), "loc"),
    unlist(lapply(instr, `[[`, "input"))
  ))
  locs <- locs[!is.na(locs)]
  n <- length(locs)
  p <- length(instr)
  A <- matrix(0, p, n, dimnames = list(NULL, locs))
  bx <- numeric(p)
  by <- numeric(p)
  for (i in seq_along(instr)) {
    ins <- instr[[i]]
    if (is.null(ins$input)) {
      A[i, ins$loc] <- 1
      xy <- ins$pos
      bx[i] <- xy[1L]
      by[i] <- xy[2L]
    } else if (length(ins$input) == 1L) {
      A[i, ins$loc] <- 1
      A[i, ins$input] <- -1
      bx[i] <- ins$offset[1L]
      by[i] <- ins$offset[2L]
    } else {
      A[i, ins$loc] <- 2
      A[i, ins$input[1L]] <- -1
      A[i, ins$input[2L]] <- -1
    }
  }
  list(A = A, bx = bx, by = by)
}

linsys <- linear_system(instr)

# Part 1
get_location <- function(loc, A, bx, by) {
  e <- numeric(ncol(A))
  e[match(loc, colnames(A))] <- 1
  w <- qr.solve(t(A), e)
  pos <- c(
    x = sum(w * bx),
    y = sum(w * by)
  )
  round(pos)
}

shovel_loc <- get_location("SHOVEL", linsys$A, linsys$bx, linsys$by)
result1 <- paste0(shovel_loc, collapse = ",")
result1

# Part 2
x_loc <- get_location("X", linsys$A, linsys$bx, linsys$by)
result2 <- paste0(x_loc, collapse = ",")
result2
