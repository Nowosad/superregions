.sr_merge_mst <- function(neighbors, vals, dist_one, n_regions, max_distance) {
  n <- nrow(vals)
  pair_data <- .sr_pairs_adjacent(neighbors, vals, dist_one)
  pairs <- pair_data$pairs
  dists <- pair_data$dists
  if (length(pairs) == 0) {
    return(seq_len(n))
  }

  ord <- order(dists)
  pairs <- pairs[ord, , drop = FALSE]
  dists <- dists[ord]

  parent <- seq_len(n)

  mst_edges <- list()
  mst_weights <- numeric(0)
  for (k in seq_len(nrow(pairs))) {
    i <- pairs[k, 1]
    j <- pairs[k, 2]
    ri <- .sr_find_root(parent, i)
    rj <- .sr_find_root(parent, j)
    if (ri != rj) {
      parent[rj] <- ri
      mst_edges[[length(mst_edges) + 1L]] <- c(i, j)
      mst_weights[length(mst_weights) + 1L] <- dists[k]
      if (length(mst_edges) == n - 1) break
    }
  }
  if (length(mst_edges) == 0) {
    return(seq_len(n))
  }

  keep_edges <- rep(TRUE, length(mst_edges))
  if (!is.null(n_regions)) {
    # Forest may have multiple connected components; only cut within components.
    n_components <- length(unique(.sr_groups_from_parent(parent)))
    cuts <- n_regions - n_components
    if (cuts > 0) {
      cut_idx <- order(mst_weights, decreasing = TRUE)[seq_len(cuts)]
      keep_edges[cut_idx] <- FALSE
    }
  } else if (!is.null(max_distance)) {
    keep_edges <- mst_weights <= max_distance
  }

  parent <- seq_len(n)
  for (k in seq_along(mst_edges)) {
    if (!keep_edges[k]) next
    i <- mst_edges[[k]][1]
    j <- mst_edges[[k]][2]
    ri <- .sr_find_root(parent, i)
    rj <- .sr_find_root(parent, j)
    if (ri != rj) {
      parent[rj] <- ri
    }
  }

  .sr_groups_from_parent(parent)
}
