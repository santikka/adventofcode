# Data
program <- scan("2026/inputs/day02_input.txt", what = character())
instr <- strsplit(program, "", fixed = TRUE)[[1]]
dist <- matrix((c(0, 5:1) + rep(0:5, each = 6)) %% 6, 6, 6)
diag(dist) <- 6
colors <- c("r", "o", "y", "g", "b", "v")
dimnames(dist) <- list(colors, colors)

# Part 1
result1 <-  sum(dist[cbind(c("r", instr[-length(instr)]), instr)])
result1

# Part 2
result2 <- sum(table(instr)) * 6 - 5
result2
