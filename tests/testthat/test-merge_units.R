make_units <- function() {
  data.frame(
    value1 = c(1, 1.1, 5, 5.2),
    value2 = c(1, 1.2, 4.8, 5.0),
    w = c(1, 2, 1, 3)
  )
}

make_neighbors <- function() {
  list(
    c(2L, 3L),
    c(1L, 4L),
    c(1L, 4L),
    c(2L, 3L)
  )
}

make_polygons <- function() {
  bb <- sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 4, ymax = 4), crs = sf::st_crs(3857)))
  g <- sf::st_make_grid(bb, n = c(2, 2))
  sf::st_sf(
    value1 = c(1, 1.1, 5, 5.2),
    value2 = c(1, 1.2, 4.8, 5.0),
    geometry = g
  )
}

test_that("merge_units returns sr_partition", {
  x <- make_units()
  part <- merge_units(
    x = x,
    using = strategy_greedy(n_regions = 2),
    neighbors = make_neighbors(),
    weights = "w"
  )
  expect_s3_class(part, "sr_partition")
  expect_length(part$group, nrow(x))
  expect_equal(part$n_groups, 2)
})

test_that("merge_units rejects unsupported neighbor formats", {
  x <- make_units()
  edges <- data.frame(from = c(1, 2, 3), to = c(2, 3, 4))
  expect_error(
    merge_units(
      x = x,
      using = strategy_mst(n_regions = 2),
      neighbors = edges
    ),
    "adjacency list",
    fixed = FALSE
  )
})

test_that("merge_units works with sf points when neighbors are supplied", {
  pts <- sf::st_as_sf(
    data.frame(v = c(1, 1.1, 5, 5.2), x = c(0, 1, 2, 3), y = c(0, 0, 0, 0)),
    coords = c("x", "y"),
    crs = sf::st_crs(3857)
  )
  neighbors <- list(c(2L), c(1L, 3L), c(2L, 4L), c(3L))
  part <- merge_units(
    x = pts,
    using = strategy_greedy(n_regions = 2),
    neighbors = neighbors
  )
  expect_s3_class(part, "sr_partition")
  expect_equal(part$n_groups, 2)
})

test_that("merge_units auto-selects numeric columns including x and y", {
  x <- data.frame(
    x = c(0, 1, 2, 3),
    y = c(0, 0, 1, 1),
    v = c(1, 1.1, 5, 5.2)
  )
  part <- merge_units(
    x = x,
    using = strategy_greedy(n_regions = 2),
    neighbors = make_neighbors()
  )
  expect_setequal(part$value_cols, c("x", "y", "v"))
})

test_that("merge_units warns when dropping value columns with NA", {
  x <- data.frame(
    a = c(1, 1.1, 5, 5.2),
    b = c(1, NA, 4.8, 5.0)
  )
  expect_warning(
    part <- merge_units(
      x = x,
      using = strategy_greedy(n_regions = 2),
      neighbors = make_neighbors()
    ),
    "Dropping value columns with NA",
    fixed = FALSE
  )
  expect_equal(part$value_cols, "a")
})

test_that("aggregate_units returns grouped weighted means", {
  x <- make_units()
  part <- merge_units(
    x = x,
    using = strategy_greedy(n_regions = 2),
    neighbors = make_neighbors(),
    weights = "w"
  )
  out <- aggregate_units(x, part, weights = "w", value_cols = "value1")
  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 2)
  expect_true(all(c("group_id", "n_members", "weight_sum", "value1") %in% names(out)))
  expect_equal(sum(out$weight_sum), sum(x$w))
})

test_that("dissolve_units dissolves polygon geometries by partition", {
  x <- make_polygons()
  neighbors <- sf::st_touches(sf::st_geometry(x))
  part <- merge_units(
    x = x,
    using = strategy_greedy(n_regions = 2),
    neighbors = neighbors,
    weights = "area"
  )
  out_geom <- dissolve_units(sf::st_geometry(x), part)
  expect_s3_class(out_geom, "sfc")
  expect_equal(length(out_geom), part$n_groups)
})

test_that("merge_units validates neighbor size", {
  x <- make_units()
  expect_error(
    merge_units(
      x = x,
      using = strategy_greedy(n_regions = 2),
      neighbors = list(2L, 1L)
    ),
    "length nrow\\(x\\)",
    fixed = FALSE
  )
})

test_that("merge_units errors when n_regions is below connected components", {
  x <- make_units()
  neighbors <- list(2L, 1L, 4L, 3L)
  expect_error(
    merge_units(
      x = x,
      using = strategy_greedy(n_regions = 1),
      neighbors = neighbors
    ),
    "connected components",
    fixed = FALSE
  )
})

test_that("merge_units mst honors n_regions on disconnected graphs", {
  x <- make_units()
  neighbors <- list(2L, 1L, 4L, 3L)
  part <- merge_units(
    x = x,
    using = strategy_mst(n_regions = 2),
    neighbors = neighbors
  )
  expect_equal(part$n_groups, 2)
})
