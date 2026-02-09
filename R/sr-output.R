.sr_dissolve_geoms <- function(geoms, crs_x) {
  out <- vector("list", length(geoms))
  for (k in seq_along(geoms)) {
    g <- sf::st_sfc(geoms[[k]], crs = crs_x)
    g_type <- sf::st_geometry_type(g)
    if (any(g_type %in% c("MULTIPOLYGON", "GEOMETRYCOLLECTION"))) {
      g <- suppressWarnings(sf::st_cast(g, "POLYGON"))
      g <- sf::st_union(g)
    }
    if (length(g) == 0) {
      g <- sf::st_sfc(geoms[[k]], crs = crs_x)
    }
    out[[k]] <- g[[1]]
  }
  sf::st_sfc(out, crs = crs_x)
}

.sr_finalize_groups <- function(
  x, geoms, group, vals_out, w_out, value_cols, weight_is_col, has_xy, weights, crs_x
) {
  group_keys <- sort(unique(group))
  group_lookup <- stats::setNames(seq_along(group_keys), as.character(group_keys))
  group_dense <- unname(group_lookup[as.character(group)])

  if (length(group_dense) != nrow(x) || anyNA(group_dense)) {
    stop("Internal error: invalid group assignments", call. = FALSE)
  }

  n_groups <- length(group_keys)
  if (nrow(vals_out) != n_groups || length(w_out) != n_groups) {
    stop("Internal error: group summaries do not match group assignments", call. = FALSE)
  }

  geom_idx <- split(seq_len(nrow(x)), group_dense)
  keep <- vapply(geom_idx, function(idx) idx[1L], integer(1))
  out <- x[keep, , drop = FALSE]
  out_geom <- sf::st_sfc(lapply(geom_idx, function(idx) sf::st_union(geoms[idx])[[1]]), crs = crs_x)
  out$geometry <- .sr_dissolve_geoms(out_geom, crs_x)
  out[value_cols] <- vals_out

  if (isTRUE(weight_is_col)) {
    out[[weights]] <- w_out
  }
  if (isTRUE(has_xy)) {
    coords <- sf::st_coordinates(sf::st_centroid(out$geometry))
    out$x <- coords[, 1]
    out$y <- coords[, 2]
  }

  out$region_id <- seq_len(nrow(out))
  if ("supercells" %in% names(out)) {
    out$supercells <- seq_len(nrow(out))
  }

  out
}
