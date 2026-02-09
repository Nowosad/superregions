.sr_prepare_dist_fun <- function(dist_fun) {
  if (is.function(dist_fun)) {
    return(function(a, b) {
      d <- dist_fun(a, b)
      if (!is.numeric(d) || length(d) != 1 || is.na(d) || !is.finite(d)) {
        stop("Custom dist_fun must return one finite numeric value", call. = FALSE)
      }
      as.numeric(d)
    })
  }

  if (!is.character(dist_fun) || length(dist_fun) != 1 || is.na(dist_fun)) {
    stop("dist_fun must be a function or a single string", call. = FALSE)
  }

  if (identical(dist_fun, "euclidean")) {
    return(function(a, b) sqrt(sum((a - b)^2)))
  }

  if (identical(dist_fun, "jsd")) {
    return(function(a, b) {
      ab <- a + b
      t1 <- ifelse(a == 0 | ab == 0, 0, a * log2((2 * a) / ab))
      t2 <- ifelse(b == 0 | ab == 0, 0, b * log2((2 * b) / ab))
      0.5 * sum(t1 + t2)
    })
  }

  if (identical(dist_fun, "dtw")) {
    if (!requireNamespace("dtw", quietly = TRUE)) {
      stop("dist_fun = 'dtw' requires the 'dtw' package", call. = FALSE)
    }
    return(function(a, b) dtw::dtw(a, b, distance.only = TRUE)$distance)
  }

  if (identical(dist_fun, "dtw2d")) {
    if (!requireNamespace("dtw", quietly = TRUE)) {
      stop("dist_fun = 'dtw2d' requires the 'dtw' package", call. = FALSE)
    }
    return(function(a, b) {
      if ((length(a) %% 2) != 0 || length(a) != length(b)) {
        stop("dtw2d distance requires vectors of equal even length", call. = FALSE)
      }
      n <- length(a) / 2
      a_xy <- cbind(a[(n + 1):(2 * n)], a[seq_len(n)])
      b_xy <- cbind(b[(n + 1):(2 * n)], b[seq_len(n)])
      dtw::dtw(a_xy, b_xy, distance.only = TRUE)$distance
    })
  }

  if (!(dist_fun %in% philentropy::getDistMethods())) {
    stop("Unsupported dist_fun; provide a supported string or a custom function", call. = FALSE)
  }

  function(a, b) {
    d <- philentropy::dist_one_one(a, b, dist_fun, NA_real_, FALSE, "log2")
    as.numeric(d)
  }
}
