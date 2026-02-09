.sr_merge_fh <- function(geoms, vals, w, dist_one, merge_strength) {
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
  comp_size <- rep(1L, n)
  comp_int <- rep(0.0, n)

  for (k in seq_len(nrow(pairs))) {
    i <- pairs[k, 1]
    j <- pairs[k, 2]
    ri <- find_root(i)
    rj <- find_root(j)
    if (ri == rj) next
    w_ij <- dists[k]
    thresh_i <- comp_int[ri] + merge_strength / comp_size[ri]
    thresh_j <- comp_int[rj] + merge_strength / comp_size[rj]
    if (w_ij <= min(thresh_i, thresh_j)) {
      if (comp_size[ri] < comp_size[rj]) {
        tmp <- ri
        ri <- rj
        rj <- tmp
      }
      parent[rj] <- ri
      comp_size[ri] <- comp_size[ri] + comp_size[rj]
      comp_int[ri] <- max(comp_int[ri], comp_int[rj], w_ij)
    }
  }

  groups <- vapply(seq_len(n), find_root, integer(1))
  .sr_aggregate_components(groups, vals, w)
}
