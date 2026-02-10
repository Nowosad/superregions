.sr_resolve_value_cols <- function(
  x_df,
  value_cols,
  weights,
  verbose,
  exclude_cols = character(0)
) {
  if (is.null(value_cols)) {
    skip_cols <- unique(exclude_cols)
    if (is.character(weights) && length(weights) == 1 && weights %in% names(x_df)) {
      skip_cols <- c(skip_cols, weights)
    }
    value_cols <- setdiff(names(x_df), skip_cols)
    value_cols <- value_cols[vapply(x_df[, value_cols, drop = FALSE], is.numeric, logical(1))]
  } else {
    if (!is.character(value_cols) || length(value_cols) == 0) {
      stop("value_cols must be NULL or a non-empty character vector", call. = FALSE)
    }
    missing_cols <- setdiff(value_cols, names(x_df))
    if (length(missing_cols) > 0) {
      stop("value_cols not found in x: ", paste(missing_cols, collapse = ", "), call. = FALSE)
    }
    non_numeric <- value_cols[!vapply(x_df[, value_cols, drop = FALSE], is.numeric, logical(1))]
    if (length(non_numeric) > 0) {
      stop("All value_cols must be numeric: ", paste(non_numeric, collapse = ", "), call. = FALSE)
    }
  }

  if (length(value_cols) == 0) {
    stop("No numeric value columns found for merging", call. = FALSE)
  }

  value_mat <- x_df[, value_cols, drop = FALSE]
  na_cols <- colSums(is.na(value_mat)) > 0
  if (any(na_cols)) {
    dropped <- value_cols[na_cols]
    value_cols <- value_cols[!na_cols]
    if (length(value_cols) == 0) {
      stop("All selected value columns contain NA; cannot compute distances", call. = FALSE)
    }
    warning(
      "Dropping value columns with NA: ",
      paste(dropped, collapse = ", "),
      call. = FALSE
    )
  }

  value_cols
}

.sr_resolve_weights <- function(x, x_df, weights) {
  weight_is_col <- is.character(weights) &&
    length(weights) == 1 &&
    !identical(weights, "area") &&
    (weights %in% names(x_df))

  if (is.null(weights)) {
    w <- rep(1, nrow(x_df))
  } else if (is.character(weights) && length(weights) == 1) {
    if (weights == "area") {
      if (!inherits(x, "sf")) {
        stop("weights = 'area' requires sf input with polygon geometries", call. = FALSE)
      }
      w <- as.numeric(sf::st_area(x))
    } else if (weight_is_col) {
      w <- as.numeric(x_df[[weights]])
    } else {
      stop("weights must be 'area', a column name, or a numeric vector", call. = FALSE)
    }
  } else if (is.numeric(weights) && length(weights) == nrow(x_df)) {
    w <- as.numeric(weights)
  } else {
    stop("weights must be 'area', a column name, or a numeric vector", call. = FALSE)
  }

  if (any(!is.finite(w)) || any(w <= 0)) {
    stop("weights must contain finite positive values", call. = FALSE)
  }

  list(weights = w, is_col = weight_is_col)
}

.sr_validate_using <- function(using, n_input) {
  if (!inherits(using, "sr_strategy")) {
    stop(
      "using must be a strategy object from strategy_greedy(), strategy_mst(), or strategy_fh()",
      call. = FALSE
    )
  }

  strategy_name <- using$name
  if (!is.character(strategy_name) || length(strategy_name) != 1 || is.na(strategy_name)) {
    stop("Invalid strategy object: missing strategy name", call. = FALSE)
  }
  if (!(strategy_name %in% c("greedy", "mst", "fh"))) {
    stop("Unsupported strategy in using: ", strategy_name, call. = FALSE)
  }

  params <- using$params
  if (!is.list(params)) {
    stop("Invalid strategy object: parameters must be a list", call. = FALSE)
  }

  get_opt <- function(name) {
    if (name %in% names(params)) params[[name]] else NULL
  }

  n_regions <- get_opt("n_regions")
  max_distance <- get_opt("max_distance")
  merge_strength <- get_opt("merge_strength")

  if (strategy_name != "fh" && is.null(n_regions) && is.null(max_distance)) {
    stop("Provide n_regions or max_distance in the selected strategy", call. = FALSE)
  }

  if (!is.null(n_regions)) {
    if (!is.numeric(n_regions) || length(n_regions) != 1 || is.na(n_regions) || n_regions < 1) {
      stop("n_regions must be a single positive number", call. = FALSE)
    }
    if (n_regions > n_input) {
      stop("n_regions cannot exceed the number of input regions", call. = FALSE)
    }
    n_regions <- as.integer(round(n_regions))
  }

  if (!is.null(max_distance)) {
    if (!is.numeric(max_distance) || length(max_distance) != 1 || is.na(max_distance) || max_distance < 0) {
      stop("max_distance must be a single non-negative number", call. = FALSE)
    }
  }

  if (strategy_name == "fh") {
    if (is.null(merge_strength) || !is.numeric(merge_strength) || length(merge_strength) != 1 || is.na(merge_strength)) {
      stop("Provide merge_strength as a single numeric value in strategy_fh()", call. = FALSE)
    }
  }

  list(
    name = strategy_name,
    n_regions = n_regions,
    max_distance = max_distance,
    merge_strength = merge_strength
  )
}

.sr_validate_partition <- function(partition, n_input) {
  if (!inherits(partition, "sr_partition")) {
    stop("partition must be an sr_partition object from merge_units()", call. = FALSE)
  }

  group <- as.integer(partition$group)
  if (length(group) != n_input || anyNA(group) || any(group < 1L)) {
    stop("Invalid partition object: group must be positive integers with length nrow(x)", call. = FALSE)
  }

  invisible(group)
}
