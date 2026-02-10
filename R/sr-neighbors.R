.sr_normalize_neighbors <- function(neighbors, n_input) {
  n_input <- as.integer(n_input)

  # Extension hook:
  # Add support for edge lists or adjacency matrices here when needed.
  if (!is.list(neighbors) || is.data.frame(neighbors)) {
    stop(
      "For now, neighbors must be an adjacency list (e.g., sf::st_touches output)",
      call. = FALSE
    )
  }
  if (length(neighbors) != n_input) {
    stop("neighbors must have length nrow(x)", call. = FALSE)
  }

  out <- lapply(seq_len(n_input), function(i) {
    nb <- as.integer(neighbors[[i]])
    if (length(nb) == 0) {
      return(integer(0))
    }
    if (anyNA(nb)) {
      stop("neighbors must use integer node indices", call. = FALSE)
    }
    if (any(nb < 1L | nb > n_input)) {
      stop("neighbors contain indices outside 1:nrow(x)", call. = FALSE)
    }
    unique(nb[nb != i])
  })

  for (i in seq_len(n_input)) {
    if (length(out[[i]]) == 0) next
    for (j in out[[i]]) {
      out[[j]] <- c(out[[j]], i)
    }
  }

  lapply(out, function(nb) sort(unique(nb)))
}
