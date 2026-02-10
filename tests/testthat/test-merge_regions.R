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
  out <- merge_regions(x, using = strategy_greedy(n_regions = 2))
  expect_s3_class(out, "sf")
  expect_equal(nrow(out), 2)
  expect_true("region_id" %in% names(out))
})

test_that("merge_regions respects max_distance threshold", {
  x <- make_regions()
  out <- merge_regions(x, using = strategy_greedy(max_distance = 0.01))
  expect_equal(nrow(out), 4)
})

test_that("merge_regions supports selected value_cols and weight column", {
  x <- make_regions()
  out <- merge_regions(
    x,
    using = strategy_greedy(n_regions = 2),
    weights = "w",
    value_cols = "value1"
  )
  expect_true("w" %in% names(out))
  expect_true("value1" %in% names(out))
  expect_false("value2" %in% names(out))
  expect_equal(nrow(out), 2)
})

test_that("merge_regions keeps output schema stable for small inputs", {
  x <- make_regions()[1, ]
  out <- merge_regions(
    x,
    using = strategy_greedy(max_distance = 0.01),
    weights = "w",
    value_cols = "value1"
  )
  expect_equal(nrow(out), 1)
  expect_setequal(names(out), c("geometry", "value1", "w", "region_id"))
})

test_that("merge_regions validates using strategy arguments", {
  x <- make_regions()
  expect_error(
    merge_regions(x, using = strategy_greedy()),
    "n_regions or max_distance",
    fixed = FALSE
  )
  expect_error(
    merge_regions(x, using = strategy_fh(merge_strength = NULL)),
    "merge_strength",
    fixed = FALSE
  )
  expect_error(
    merge_regions(x, using = "greedy"),
    "using must be a strategy object",
    fixed = FALSE
  )
})

test_that("merge_regions supports fh and mst strategies", {
  x <- make_regions()
  out_fh <- merge_regions(x, using = strategy_fh(merge_strength = 0.5))
  expect_s3_class(out_fh, "sf")
  expect_true(nrow(out_fh) >= 1)

  out_mst <- merge_regions(x, using = strategy_mst(n_regions = 2))
  expect_s3_class(out_mst, "sf")
  expect_equal(nrow(out_mst), 2)
})

test_that("strategy constructors create strategy objects", {
  expect_s3_class(strategy_greedy(n_regions = 2), "sr_strategy")
  expect_s3_class(strategy_mst(max_distance = 0.1), "sr_strategy")
  expect_s3_class(strategy_fh(merge_strength = 0.5), "sr_strategy")
})
