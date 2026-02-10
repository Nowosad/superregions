#' Merge Units by Value Similarity
#'
#' Merges connected units using value-space distances and a supplied neighborhood
#' graph. This is the graph-first core used by [merge_regions()].
#'
#' @param x A data frame-like object with one row per unit. Can be an [sf::sf]
#' object (geometry is ignored by this function) or a regular [data.frame].
#' @param using A strategy object created by [strategy_greedy()],
#' [strategy_mst()], or [strategy_fh()].
#' @param neighbors Neighborhood graph of allowable merges as an adjacency list
#' (`list` of integer vectors, one entry per row in `x`). This is the native
#' format returned by [sf::st_touches()]. Additional neighbor formats may be
#' supported in future versions.
#' @param dist_fun Distance function used to compare unit values. Provide one of
#' `"euclidean"`, `"jsd"`, `"dtw"`, `"dtw2d"`, any method from
#' `philentropy::getDistMethods()`, or a custom function accepting two numeric
#' vectors and returning a single numeric distance.
#' @param value_cols Optional character vector of numeric columns used for
#' distance calculations. If `NULL`, numeric columns are selected automatically.
#' @param weights Optional unit weights. For [strategy_greedy()] they are used
#' when updating merged values. For [strategy_mst()] and [strategy_fh()], they
#' do not affect partitioning. Use `NULL` for equal weights, `"area"` for
#' polygon `sf` input, a column name in `x`, or a numeric vector with length
#' `nrow(x)`.
#' @param exclude_cols Optional character vector of column names excluded only
#' during automatic `value_cols` selection (`value_cols = NULL`). This is mainly
#' useful for wrapper functions such as [merge_regions()].
#' @param verbose Logical. If `TRUE`, prints progress messages.
#'
#' @return An object of class `"sr_partition"` with:
#' \describe{
#'   \item{group}{Integer group assignment per input row.}
#'   \item{n_groups}{Number of output groups.}
#'   \item{strategy}{Validated strategy object used for merging.}
#'   \item{value_cols}{Value columns used during distance calculations.}
#'   \item{call}{Matched function call.}
#' }
#' @export
merge_units <- function(
  x,
  using,
  neighbors,
  dist_fun = "euclidean",
  value_cols = NULL,
  weights = NULL,
  exclude_cols = character(0),
  verbose = FALSE
) {
  if (!inherits(x, "sf") && !is.data.frame(x)) {
    stop("x must be an sf or data.frame object", call. = FALSE)
  }
  if (!is.character(exclude_cols)) {
    stop("exclude_cols must be a character vector", call. = FALSE)
  }
  if (!is.logical(verbose) || length(verbose) != 1 || is.na(verbose)) {
    stop("verbose must be TRUE or FALSE", call. = FALSE)
  }

  x_df <- if (inherits(x, "sf")) sf::st_drop_geometry(x) else as.data.frame(x)
  n_input <- nrow(x_df)
  using <- .sr_validate_using(using, n_input)
  neighbors <- .sr_normalize_neighbors(neighbors, n_input)
  value_cols <- .sr_resolve_value_cols(
    x_df = x_df,
    value_cols = value_cols,
    weights = weights,
    verbose = verbose,
    exclude_cols = exclude_cols
  )
  if (n_input == 0) {
    return(.sr_new_partition(integer(0), using, value_cols, match.call()))
  }
  if (!is.null(using$n_regions)) {
    n_comp <- .sr_count_components(neighbors)
    if (using$n_regions < n_comp) {
      stop(
        sprintf(
          "n_regions (%d) cannot be smaller than the number of connected components in neighbors (%d)",
          using$n_regions, n_comp
        ),
        call. = FALSE
      )
    }
  }

  vals <- as.matrix(x_df[, value_cols, drop = FALSE])
  storage.mode(vals) <- "double"

  w <- if (using$name == "greedy") {
    .sr_resolve_weights(x, x_df, weights)$weights
  } else {
    NULL
  }

  dist_one <- .sr_prepare_dist_fun(dist_fun)
  group <- switch(using$name,
    greedy = .sr_merge_greedy(neighbors, vals, w, using$n_regions, using$max_distance, dist_one, verbose),
    fh = .sr_merge_fh(neighbors, vals, dist_one, using$merge_strength),
    mst = .sr_merge_mst(neighbors, vals, dist_one, using$n_regions, using$max_distance)
  )

  .sr_new_partition(group, using, value_cols, match.call())
}
