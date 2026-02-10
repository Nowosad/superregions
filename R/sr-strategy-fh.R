.sr_merge_fh <- function(neighbors, vals, dist_one, merge_strength) {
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
  comp_size <- rep(1L, n)
  comp_int <- rep(0.0, n)

  for (k in seq_len(nrow(pairs))) {
    i <- pairs[k, 1]
    j <- pairs[k, 2]
    ri <- .sr_find_root(parent, i)
    rj <- .sr_find_root(parent, j)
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

  .sr_groups_from_parent(parent)
}
