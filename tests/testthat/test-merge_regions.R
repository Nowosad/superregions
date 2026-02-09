make_regions <- function() {
  bb <- sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 4, ymax = 4), crs = sf::st_crs(3857)))
  g <- sf::st_make_grid(bb, n = c(2, 2))
  sf::st_sf(
    region_id = 1:4,
    value1 = c(1, 1.1, 5, 5.2),
    value2 = c(1, 1.2, 4.8, 5.0),
    w = c(1, 2, 1, 3),
    geometry = g
  )
}

test_that("merge_regions works with greedy + n_regions", {
  x <- make_regions()
  out <- merge_regions(x, strategy = "greedy", control = list(n_regions = 2))
  expect_s3_class(out, "sf")
  expect_equal(nrow(out), 2)
  expect_true("region_id" %in% names(out))
})

test_that("merge_regions respects max_distance threshold", {
  x <- make_regions()
  out <- merge_regions(x, strategy = "greedy", control = list(max_distance = 0.01))
  expect_equal(nrow(out), 4)
})

test_that("merge_regions supports selected value_cols and weight column", {
  x <- make_regions()
  out <- merge_regions(
    x,
    strategy = "greedy",
    control = list(n_regions = 2),
    weights = "w",
    value_cols = "value1"
  )
  expect_true("w" %in% names(out))
  expect_true("value1" %in% names(out))
  expect_equal(nrow(out), 2)
})

test_that("merge_regions validates control arguments", {
  x <- make_regions()
  expect_error(
    merge_regions(x, strategy = "greedy", control = list()),
    "control\\$n_regions or control\\$max_distance",
    fixed = FALSE
  )
  expect_error(
    merge_regions(x, strategy = "fh", control = list()),
    "control\\$merge_strength",
    fixed = FALSE
  )
})

test_that("merge_regions supports fh and mst strategies", {
  x <- make_regions()
  out_fh <- merge_regions(x, strategy = "fh", control = list(merge_strength = 0.5))
  expect_s3_class(out_fh, "sf")
  expect_true(nrow(out_fh) >= 1)

  out_mst <- merge_regions(x, strategy = "mst", control = list(n_regions = 2))
  expect_s3_class(out_mst, "sf")
  expect_equal(nrow(out_mst), 2)
})

test_that("finalize_groups supports sparse group ids", {
  x <- make_regions()
  vals_out <- matrix(c(10, 20, 30, 40), nrow = 2, byrow = TRUE)
  colnames(vals_out) <- c("value1", "value2")
  w_out <- c(3, 4)

  finalize_groups <- getFromNamespace(".sr_finalize_groups", "superregions")
  out <- finalize_groups(
    x = x,
    geoms = sf::st_geometry(x),
    group = c(20L, 20L, 40L, 40L),
    vals_out = vals_out,
    w_out = w_out,
    value_cols = c("value1", "value2"),
    weight_is_col = FALSE,
    has_xy = FALSE,
    weights = "area",
    crs_x = sf::st_crs(x)
  )

  expect_equal(nrow(out), 2)
  expect_equal(out$value1, c(10, 30))
  expect_equal(out$value2, c(20, 40))
})
