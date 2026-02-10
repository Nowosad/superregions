#' Merge Adjacent Regions by Value Similarity
#'
#' Merges adjacent polygons in an [sf::sf] object using value-space distances.
#' The function supports greedy, MST-based, and Felzenszwalb-Huttenlocher (FH)
#' style strategies.
#'
#' @param x An [sf::sf] object with polygon geometries.
#' @param dist_fun Distance function used to compare region values. Provide one of
#' `"euclidean"`, `"jsd"`, `"dtw"`, `"dtw2d"`, any method from
#' `philentropy::getDistMethods()`, or a custom function accepting two numeric
#' vectors and returning a single numeric distance.
#' @param using A strategy object created by [strategy_greedy()],
#' [strategy_mst()], or [strategy_fh()].
#' @param weights Region weights. Use `"area"` (default), a column name in `x`, or
#' a numeric vector with length `nrow(x)`.
#' @param value_cols Optional character vector of numeric columns used for distance
#' calculation and aggregated in the output. If `NULL`, numeric columns are used
#' automatically (excluding common metadata columns and the `weights` column if used).
#' @param verbose Logical. If `TRUE`, prints progress messages.
#'
#' @return An [sf::sf] object with merged polygons. Value columns are aggregated
#' using weighted means. If `weights` is a column name, that column is aggregated
#' by sum. Other original attributes are not carried over. A `region_id` column
#' is added or updated to sequential IDs.
#'
#' @details
#' Input must use projected coordinates. If `x` is in lon/lat, reproject first
#' (e.g., with [sf::st_transform()]).
#' This function is a polygon convenience wrapper around [merge_units()].
#'
#' @export
#'
#' @examples
#' bb <- sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 4, ymax = 4)))
#' g <- sf::st_make_grid(bb, n = c(2, 2))
#' x <- sf::st_sf(
#'   region_id = 1:4,
#'   value = c(1, 1.2, 5, 5.1),
#'   geometry = g
#' )
#' merge_regions(
#'   x,
#'   using = strategy_greedy(n_regions = 2)
#' )
merge_regions <- function(
  x,
  dist_fun = "euclidean",
  using,
  weights = "area",
  value_cols = NULL,
  verbose = FALSE
) {
  if (!inherits(x, "sf")) {
    stop("x must be an sf object with polygon geometries", call. = FALSE)
  }
  if (isTRUE(sf::st_is_longlat(x))) {
    stop("merge_regions() requires projected coordinates; reproject x before merging", call. = FALSE)
  }
  if (!is.logical(verbose) || length(verbose) != 1 || is.na(verbose)) {
    stop("verbose must be TRUE or FALSE", call. = FALSE)
  }

  old_s2 <- sf::sf_use_s2()
  on.exit(sf::sf_use_s2(old_s2), add = TRUE)
  sf::sf_use_s2(FALSE)

  geoms <- sf::st_geometry(x)
  neighbors <- sf::st_touches(geoms)
  partition <- merge_units(
    x = x,
    using = using,
    neighbors = neighbors,
    dist_fun = dist_fun,
    value_cols = value_cols,
    weights = weights,
    exclude_cols = c("supercells", "region_id", "x", "y"),
    verbose = verbose
  )

  x_df <- sf::st_drop_geometry(x)
  value_cols <- partition$value_cols
  agg <- aggregate_units(
    x = x,
    partition = partition,
    weights = weights,
    value_cols = value_cols
  )
  vals_out <- as.data.frame(agg[, value_cols, drop = FALSE])
  has_xy <- all(c("x", "y") %in% names(x_df))
  weight_is_col <- is.character(weights) &&
    length(weights) == 1 &&
    !identical(weights, "area") &&
    (weights %in% names(x_df))

  out <- sf::st_sf(geometry = dissolve_units(geoms, partition))
  out[value_cols] <- vals_out

  if (isTRUE(weight_is_col)) {
    out[[weights]] <- agg$weight_sum
  }
  if (isTRUE(has_xy)) {
    coords <- sf::st_coordinates(sf::st_centroid(out$geometry))
    out$x <- coords[, 1]
    out$y <- coords[, 2]
  }

  out$region_id <- seq_len(nrow(out))
  if ("supercells" %in% names(x_df)) {
    out$supercells <- seq_len(nrow(out))
  }

  out
}
