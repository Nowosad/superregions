#' Dissolve Geometries by Partition
#'
#' Dissolves geometries using groups from an `"sr_partition"` object.
#'
#' @param geometry An [sf::sf] or [sf::sfc] object with one geometry per unit.
#' @param partition A partition object returned by [merge_units()].
#'
#' @return An [sf::sfc] object with one dissolved geometry per group.
#' @export
dissolve_units <- function(geometry, partition) {
  geoms <- if (inherits(geometry, "sf")) {
    sf::st_geometry(geometry)
  } else if (inherits(geometry, "sfc")) {
    geometry
  } else {
    stop("geometry must be an sf or sfc object", call. = FALSE)
  }

  group <- .sr_validate_partition(partition, length(geoms))
  crs_x <- sf::st_crs(geoms)

  group_dense <- .sr_group_dense(group)$group
  geom_idx <- split(seq_along(geoms), group_dense)
  out_geom <- sf::st_sfc(lapply(geom_idx, function(idx) sf::st_union(geoms[idx])[[1]]), crs = crs_x)

  .sr_dissolve_geoms(out_geom, crs_x)
}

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
