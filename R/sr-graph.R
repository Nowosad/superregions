.sr_pairs_adjacent <- function(geoms, vals, dist_one) {
  adj <- sf::st_touches(geoms)
  if (length(adj) == 0) {
    return(list(pairs = matrix(integer(0), ncol = 2), dists = numeric(0)))
  }

  pairs_list <- lapply(seq_along(adj), function(i) {
    nb <- adj[[i]]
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

  list(pairs = pairs, dists = dists)
}

.sr_aggregate_components <- function(groups, vals, w) {
  keep_ids <- sort(unique(groups))
  id_map <- stats::setNames(seq_len(length(keep_ids)), keep_ids)
  group_ids <- unname(id_map[as.character(groups)])

  new_vals <- matrix(0, nrow = length(keep_ids), ncol = ncol(vals))
  new_w <- numeric(length(keep_ids))
  for (idx in seq_along(groups)) {
    gid <- group_ids[idx]
    wi <- w[idx]
    new_vals[gid, ] <- new_vals[gid, ] + wi * vals[idx, ]
    new_w[gid] <- new_w[gid] + wi
  }
  new_vals <- new_vals / new_w

  list(group = group_ids, vals = new_vals, w = new_w)
}
