.sr_merge_greedy <- function(geoms, vals, w, n_regions, max_distance, dist_one, verbose) {
  n0 <- nrow(vals)
  vals0 <- vals
  w0 <- w

  alive <- rep(TRUE, n0)
  n_alive <- n0
  neighbors <- sf::st_touches(geoms)
  parent <- seq_len(n0)
  find_root <- function(i) {
    while (parent[i] != i) {
      i <- parent[i]
    }
    i
  }

  repeat {
    if (!is.null(n_regions) && n_alive <= n_regions) break
    min_dist <- Inf
    i <- NA_integer_
    j <- NA_integer_
    for (idx in which(alive)) {
      nb <- neighbors[[idx]]
      if (length(nb) == 0) next
      for (k in nb) {
        if (!alive[k] || k <= idx) next
        d <- dist_one(vals[idx, ], vals[k, ])
        if (!is.finite(d)) next
        if (d < min_dist) {
          min_dist <- d
          i <- idx
          j <- k
        }
      }
    }
    if (!is.finite(min_dist)) break
    if (!is.null(max_distance) && min_dist > max_distance) break

    if (isTRUE(verbose)) {
      message(sprintf("Merging %d and %d (dist=%.4f)", i, j, min_dist))
    }

    w_i <- w[i]
    w_j <- w[j]
    w_new <- w_i + w_j
    vals[i, ] <- (w_i * vals[i, ] + w_j * vals[j, ]) / w_new
    w[i] <- w_new

    old_i <- neighbors[[i]]
    old_j <- neighbors[[j]]
    new_neighbors <- union(old_i, old_j)
    new_neighbors <- setdiff(new_neighbors, c(i, j))
    new_neighbors <- new_neighbors[alive[new_neighbors]]

    for (k in old_j) {
      if (!alive[k] || k == i) next
      nk <- neighbors[[k]]
      nk <- nk[nk != j]
      if (!(i %in% nk)) nk <- c(nk, i)
      neighbors[[k]] <- nk
    }
    for (k in old_i) {
      if (!alive[k] || k == j) next
      nk <- neighbors[[k]]
      nk <- nk[nk != j]
      neighbors[[k]] <- nk
    }
    neighbors[[i]] <- new_neighbors
    neighbors[[j]] <- integer(0)

    alive[j] <- FALSE
    n_alive <- n_alive - 1L
    parent[j] <- i
  }

  groups <- vapply(seq_len(n0), find_root, integer(1))
  .sr_aggregate_components(groups, vals0, w0)
}
