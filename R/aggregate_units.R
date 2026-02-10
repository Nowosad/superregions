#' Aggregate Unit Values by Partition
#'
#' Aggregates values for each group from an `"sr_partition"` result.
#'
#' @param x A data frame-like object with one row per unit.
#' @param partition A partition object returned by [merge_units()].
#' @param weights Optional unit weights. Use `NULL` for equal weights, `"area"`
#' for polygon `sf` input, a column name in `x`, or a numeric vector.
#' @param value_cols Optional character vector of numeric columns to aggregate.
#' If `NULL`, numeric columns are selected automatically.
#' @param verbose Logical. If `TRUE`, prints progress messages from value-column
#' selection.
#'
#' @return A [data.frame] with one row per group containing `group_id`,
#' `n_members`, `weight_sum`, and weighted means for selected value columns.
#' @export
aggregate_units <- function(
  x,
  partition,
  weights = NULL,
  value_cols = NULL,
  verbose = FALSE
) {
  if (!inherits(x, "sf") && !is.data.frame(x)) {
    stop("x must be an sf or data.frame object", call. = FALSE)
  }
  if (!is.logical(verbose) || length(verbose) != 1 || is.na(verbose)) {
    stop("verbose must be TRUE or FALSE", call. = FALSE)
  }

  x_df <- if (inherits(x, "sf")) sf::st_drop_geometry(x) else as.data.frame(x)
  group <- .sr_validate_partition(partition, nrow(x_df))

  value_cols <- .sr_resolve_value_cols(x_df, value_cols, weights, verbose)
  vals <- as.matrix(x_df[, value_cols, drop = FALSE])
  storage.mode(vals) <- "double"

  w <- .sr_resolve_weights(x, x_df, weights)$weights
  agg <- .sr_aggregate_components(group, vals, w)
  n_members <- tabulate(agg$group, nbins = nrow(agg$vals))

  out <- data.frame(
    group_id = seq_len(nrow(agg$vals)),
    n_members = as.integer(n_members),
    weight_sum = agg$w
  )
  out[value_cols] <- as.data.frame(agg$vals)
  out
}
