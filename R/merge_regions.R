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
#' @param strategy Merging strategy. One of `"greedy"`, `"fh"`, or `"mst"`.
#' @param control A named list of strategy controls:
#' \describe{
#'   \item{n_regions}{Target number of output regions (for `"greedy"` and `"mst"`).}
#'   \item{max_distance}{Maximum merge distance threshold (for `"greedy"` and `"mst"`).}
#'   \item{merge_strength}{FH parameter controlling merge aggressiveness (for `"fh"`).}
#' }
#' @param weights Region weights. Use `"area"` (default), a column name in `x`, or
#' a numeric vector with length `nrow(x)`.
#' @param value_cols Optional character vector of numeric columns used for distance
#' calculation and aggregated in the output. If `NULL`, numeric columns are used
#' automatically (excluding common metadata columns and the `weights` column if used).
#' @param verbose Logical. If `TRUE`, prints progress messages.
#'
#' @return An [sf::sf] object with merged polygons. Value columns are aggregated
#' using weighted means. If `weights` is a column name, that column is aggregated
#' by sum. A `region_id` column is added or updated to sequential IDs.
#'
#' @details
#' Input must use projected coordinates. If `x` is in lon/lat, reproject first
#' (e.g., with [sf::st_transform()]).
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
#'   strategy = "greedy",
#'   control = list(n_regions = 2)
#' )
merge_regions <- function(
  x,
  dist_fun = "euclidean",
  strategy = c("greedy", "fh", "mst"),
  control = list(n_regions = NULL, max_distance = NULL, merge_strength = NULL),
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

  strategy <- match.arg(strategy)

  if (nrow(x) < 2) {
    out <- x
    out$region_id <- seq_len(nrow(out))
    return(out)
  }

  x_df <- sf::st_drop_geometry(x)
  value_cols <- .sr_resolve_value_cols(x_df, value_cols, weights, verbose)
  vals <- as.matrix(x_df[, value_cols, drop = FALSE])
  storage.mode(vals) <- "double"
  has_xy <- all(c("x", "y") %in% names(x_df))

  weight_info <- .sr_resolve_weights(x, x_df, weights)
  w <- weight_info$weights
  weight_is_col <- weight_info$is_col

  control <- .sr_validate_control(control, strategy, nrow(x))
  n_regions <- control$n_regions
  max_distance <- control$max_distance
  merge_strength <- control$merge_strength

  geoms <- sf::st_geometry(x)
  dist_one <- .sr_prepare_dist_fun(dist_fun)
  crs_x <- sf::st_crs(x)

  res <- switch(strategy,
    greedy = .sr_merge_greedy(geoms, vals, w, n_regions, max_distance, dist_one, verbose),
    fh = .sr_merge_fh(geoms, vals, w, dist_one, merge_strength),
    mst = .sr_merge_mst(geoms, vals, w, dist_one, n_regions, max_distance)
  )

  .sr_finalize_groups(
    x = x,
    geoms = geoms,
    group = res$group,
    vals_out = res$vals,
    w_out = res$w,
    value_cols = value_cols,
    weight_is_col = weight_is_col,
    has_xy = has_xy,
    weights = weights,
    crs_x = crs_x
  )
}
