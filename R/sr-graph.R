.sr_pairs_adjacent <- function(neighbors, vals, dist_one) {
  if (length(neighbors) == 0) {
    return(list(pairs = matrix(integer(0), ncol = 2), dists = numeric(0)))
  }

  pairs_list <- lapply(seq_along(neighbors), function(i) {
    nb <- neighbors[[i]]
    nb <- nb[nb > i]
    if (length(nb) == 0) {
      return(NULL)
    }
    cbind(rep.int(i, length(nb)), nb)
  })
  pairs <- do.call(rbind, pairs_list)
  if (is.null(pairs)) {
    return(list(pairs = matrix(integer(0), ncol = 2), dists = numeric(0)))
  }

  dists <- vapply(seq_len(nrow(pairs)), function(k) {
    dist_one(vals[pairs[k, 1], ], vals[pairs[k, 2], ])
  }, numeric(1))

  if (any(!is.finite(dists))) {
    stop("dist_fun returned non-finite distances for at least one adjacent pair", call. = FALSE)
  }

  list(pairs = pairs, dists = dists)
}

.sr_find_root <- function(parent, i) {
  while (parent[i] != i) {
    i <- parent[i]
  }
  i
}

.sr_groups_from_parent <- function(parent) {
  vapply(seq_along(parent), function(i) .sr_find_root(parent, i), integer(1))
}

.sr_count_components <- function(neighbors) {
  n <- length(neighbors)
  if (n == 0L) {
    return(0L)
  }

  seen <- rep(FALSE, n)
  n_comp <- 0L
  for (start in seq_len(n)) {
    if (seen[start]) {
      next
    }
    n_comp <- n_comp + 1L
    stack <- start
    seen[start] <- TRUE
    while (length(stack) > 0L) {
      i <- stack[[length(stack)]]
      stack <- stack[-length(stack)]
      nb <- neighbors[[i]]
      if (length(nb) == 0L) {
        next
      }
      new_nb <- nb[!seen[nb]]
      if (length(new_nb) == 0L) {
        next
      }
      seen[new_nb] <- TRUE
      stack <- c(stack, new_nb)
    }
  }

  n_comp
}

.sr_aggregate_components <- function(groups, vals, w) {
  dense <- .sr_group_dense(groups)
  group_ids <- dense$group

  new_vals <- matrix(0, nrow = length(dense$keys), ncol = ncol(vals))
  new_w <- numeric(length(dense$keys))
  for (idx in seq_along(groups)) {
    gid <- group_ids[idx]
    wi <- w[idx]
    new_vals[gid, ] <- new_vals[gid, ] + wi * vals[idx, ]
    new_w[gid] <- new_w[gid] + wi
  }
  new_vals <- new_vals / new_w

  list(group = group_ids, vals = new_vals, w = new_w)
}
