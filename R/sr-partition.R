.sr_group_dense <- function(group) {
  group <- as.integer(group)
  group_keys <- sort(unique(group))
  group_lookup <- stats::setNames(seq_along(group_keys), as.character(group_keys))
  group_dense <- unname(group_lookup[as.character(group)])

  list(group = group_dense, keys = group_keys)
}

.sr_new_partition <- function(group, strategy, value_cols, call) {
  dense <- .sr_group_dense(group)

  structure(
    list(
      group = dense$group,
      n_groups = length(dense$keys),
      strategy = strategy,
      value_cols = value_cols,
      call = call
    ),
    class = "sr_partition"
  )
}
