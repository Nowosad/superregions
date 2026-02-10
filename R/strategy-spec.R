#' Greedy Merge Strategy
#'
#' Create a strategy object for greedy merging in [merge_regions()].
#'
#' @param n_regions Target number of output regions. Must be at least the number
#' of connected components in the neighborhood graph.
#' @param max_distance Maximum merge distance threshold.
#'
#' @return A strategy object for use in `merge_regions(using = ...)`.
#' @export
strategy_greedy <- function(n_regions = NULL, max_distance = NULL) {
  .sr_new_strategy("greedy", n_regions = n_regions, max_distance = max_distance)
}

#' MST Merge Strategy
#'
#' Create a strategy object for MST-based merging in [merge_regions()].
#'
#' @param n_regions Target number of output regions. Must be at least the number
#' of connected components in the neighborhood graph.
#' @param max_distance Maximum merge distance threshold.
#'
#' @return A strategy object for use in `merge_regions(using = ...)`.
#' @export
strategy_mst <- function(n_regions = NULL, max_distance = NULL) {
  .sr_new_strategy("mst", n_regions = n_regions, max_distance = max_distance)
}

#' FH Merge Strategy
#'
#' Create a strategy object for Felzenszwalb-Huttenlocher style merging in [merge_regions()].
#'
#' @param merge_strength FH parameter controlling merge aggressiveness.
#'
#' @return A strategy object for use in `merge_regions(using = ...)`.
#' @export
strategy_fh <- function(merge_strength) {
  .sr_new_strategy("fh", merge_strength = merge_strength)
}

.sr_new_strategy <- function(name, ...) {
  structure(
    list(name = name, params = list(...)),
    class = c(paste0("sr_strategy_", name), "sr_strategy")
  )
}
