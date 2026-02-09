.sr_merge_mst <- function(geoms, vals, w, dist_one, n_regions, max_distance) {
  n <- nrow(vals)
  pair_data <- .sr_pairs_adjacent(geoms, vals, dist_one)
  pairs <- pair_data$pairs
  dists <- pair_data$dists
  if (length(pairs) == 0) {
    return(list(group = seq_len(n), vals = vals, w = w))
  }

  ord <- order(dists)
  pairs <- pairs[ord, , drop = FALSE]
  dists <- dists[ord]

  parent <- seq_len(n)
  find_root <- function(i) {
    while (parent[i] != i) {
      i <- parent[i]
    }
    i
  }

  mst_edges <- list()
  mst_weights <- numeric(0)
  for (k in seq_len(nrow(pairs))) {
    i <- pairs[k, 1]
    j <- pairs[k, 2]
    ri <- find_root(i)
    rj <- find_root(j)
    if (ri != rj) {
      parent[rj] <- ri
      mst_edges[[length(mst_edges) + 1L]] <- c(i, j)
      mst_weights[length(mst_weights) + 1L] <- dists[k]
      if (length(mst_edges) == n - 1) break
    }
  }
  if (length(mst_edges) == 0) {
    return(list(group = seq_len(n), vals = vals, w = w))
  }

  keep_edges <- rep(TRUE, length(mst_edges))
  if (!is.null(n_regions)) {
    cuts <- n_regions - 1
    if (cuts > 0) {
      cut_idx <- order(mst_weights, decreasing = TRUE)[seq_len(cuts)]
      keep_edges[cut_idx] <- FALSE
    }
  } else if (!is.null(max_distance)) {
    keep_edges <- mst_weights <= max_distance
  }

  parent <- seq_len(n)
  find_root <- function(i) {
    while (parent[i] != i) {
      i <- parent[i]
    }
    i
  }
  for (k in seq_along(mst_edges)) {
    if (!keep_edges[k]) next
    i <- mst_edges[[k]][1]
    j <- mst_edges[[k]][2]
    ri <- find_root(i)
    rj <- find_root(j)
    if (ri != rj) {
      parent[rj] <- ri
    }
  }

  groups <- vapply(seq_len(n), find_root, integer(1))
  .sr_aggregate_components(groups, vals, w)
}
