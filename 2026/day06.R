# Data
connections <- readLines("2026/inputs/day06_input.txt") |>
  strsplit(split = "-", fixed = TRUE)
lhs <- vapply(connections, "[[", character(1), 1)
rhs <- vapply(connections, "[[", character(1), 2) |>
  strsplit(split = ",", fixed = TRUE)
nodes <- unique(c(lhs, unlist(rhs)))
n <- length(nodes)
adj <- matrix(0L, n, n, dimnames = list(nodes, nodes))
adj[cbind(rep(lhs, lengths(rhs)), unlist(rhs))] <- 1L
adj <- adj + t(adj)

# Part 1
build_layer <- function(nodes, pos, nxt, adj, d) {
  if (is.null(nxt)) {
    nxt <- nodes[adj[pos, ] == 1][1]
  }
  r <- d * 4 - 4
  layer <- character(r)
  layer[1] <- pos
  idx <- 1L
  while (idx < r) {
    idx <- idx + 1
    layer[idx] <- nxt
    nxt <- nodes[adj[nxt, ] == 1]
    nxt <- nxt[nxt != layer[idx - 1]]
  }
  layer
}

make_grid <- function(adj) {
  n <- ncol(adj)
  d <- sqrt(n)
  grid <- matrix("", d, d)
  nodes <- rownames(adj)
  center <- ceiling(sqrt(n) / 2.0)
  from <- 1
  to <- d
  nxt <- NULL
  layer <- NULL
  nodes_outer <- character(0L)
  nodes_previous <- character(0L)
  adj_layer <- adj
  while (d > 0) {
    if (length(nodes_outer) > 0) {
      nodes_remove <- c(nodes_outer, nodes_previous)
      corner_init <- setdiff(
        nodes[adj[nodes_outer[2], ] == 1],
        nodes_remove
      )
      nxt <- setdiff(
        nodes[adj[corner_init, ] == 1 & adj[nodes_outer[3], ] == 1],
        nodes_remove
      )
      layer <- setdiff(
        unlist(lapply(nodes_outer, \(x) nodes[adj[x, ] == 1])),
        nodes_remove
      )
    } else {
      rs <- .rowSums(adj, n, n)
      corners <- nodes[rs == 2]
      layer <- nodes[rs < 4]
      corner_init <- corners[1]
    }
    external <- setdiff(nodes, layer)
    adj_layer <- adj
    adj_layer[external, ] <- 0L
    adj_layer[, external] <- 0L
    nodes_previous <- nodes_outer
    nodes_outer <- build_layer(nodes, corner_init, nxt, adj_layer, d)
    grid[from, from:(to - 1)] <- nodes_outer[1:(d - 1)]
    grid[from:(to - 1), to] <- nodes_outer[d:(2 * d - 2)]
    grid[to, to:(from + 1)] <- nodes_outer[(2 * d - 1):(3 * d - 3)]
    grid[to:(from + 1), from] <- nodes_outer[(3 * d - 2):(4 * d - 4)]
    d <- d - 2
    from <- from + 1
    to <- to - 1
    if (d == 1) {
      grid[center, center] <- setdiff(nodes, c(grid))
    }
  }
  list(grid = grid, center = as.integer(grid[center, center]))
}

grid <- make_grid(adj)
result1 <- grid$center
result1

# Part 2
year_coords <- which(grid$grid == "2026", arr.ind = TRUE)
grid_coords <- rbind(
  which(grid$grid == "1", arr.ind = TRUE),
  which(grid$grid == "2", arr.ind = TRUE),
  which(grid$grid == "3", arr.ind = TRUE)
)
hom_source <- rbind(t(grid_coords), rep(1, 3))
hom_target <- matrix(c(47, 30, 1, 29, 59, 1, 56, 35, 1), 3, 3)
affine_map <- hom_target %*% solve(hom_source)
out <- affine_map %*% c(year_coords, 1)
result2 <- paste0(out[1], ",", out[2])
result2
