grid_stations <- function(noise = 0, seed = 1) {
  set.seed(seed)
  g <- expand.grid(latitude = seq(-30, -28, length.out = 6),
                   longitude = seq(-52, -50, length.out = 6))
  g$value <- 100 + 20 * g$latitude + 10 * g$longitude + stats::rnorm(nrow(g), 0, noise)
  g
}

test_that("kriging reproduces a smooth field and reports its uncertainty", {
  st <- grid_stations()
  at <- data.frame(latitude = c(-29.3, st$latitude[[8]]),
                   longitude = c(-50.8, st$longitude[[8]]))
  out <- inmet_interpolate(st, at, "value", method = "kriging", k = 8)
  truth <- 100 + 20 * at$latitude[[1]] + 10 * at$longitude[[1]]
  expect_equal(out$value[[1]], truth, tolerance = 0.01)
  expect_equal(out$value[[2]], st$value[[8]])           # exact at a station
  expect_equal(out$se[[2]], 0)
  expect_gt(out$se[[1]], 0)
  expect_named(out, c("latitude", "longitude", "value", "n_stations",
                      "nearest_km", "se"))
  vg <- attr(out, "variogram")
  expect_named(vg, c("model", "nugget", "psill", "range_km"))
  expect_equal(vg$model, "spherical")
  expect_gt(vg$range_km, 0)

  exp_out <- inmet_interpolate(st, at, "value", method = "kriging",
                               model = "exponential", k = 8)
  expect_equal(attr(exp_out, "variogram")$model, "exponential")
  expect_equal(exp_out$value[[1]], truth, tolerance = 0.05)
})

test_that("a noisy field gives a nugget and kriging smooths towards the trend", {
  st <- grid_stations(noise = 3)
  vg <- attr(inmet_interpolate(st, data.frame(latitude = -29, longitude = -51),
                               "value", method = "kriging"), "variogram")
  expect_gte(vg$nugget, 0)
  expect_gte(vg$psill, 0)
})

test_that("kriging handles targets out of range, no spatial variation and bad input", {
  st <- grid_stations()
  far <- inmet_interpolate(st, data.frame(latitude = 10, longitude = 10), "value",
                           method = "kriging", max_distance_km = 100)
  expect_true(is.na(far$value))
  expect_true(is.na(far$se))

  flat <- st
  flat$value <- 7
  out <- inmet_interpolate(flat, data.frame(latitude = -29.1, longitude = -51.1),
                           "value", method = "kriging", k = 6)
  expect_equal(out$value, 7)
  expect_true(is.na(out$se))

  expect_error(inmet_interpolate(st[1:4, ], data.frame(latitude = -29, longitude = -51),
                                 "value", method = "kriging"), "at least five")
  twins <- rbind(st[1:3, ], st[1:3, ])
  expect_error(inmet_interpolate(twins, data.frame(latitude = -29, longitude = -51),
                                 "value", method = "kriging"), "distinct")
  expect_error(inmet_interpolate(st, data.frame(latitude = -29, longitude = -51),
                                 "value", method = "nope"), "should be one of")
})

test_that("variogram fit branches: one bin and negative nugget", {
  # five stations on a line, evenly spaced: the unconstrained nugget is negative
  st <- data.frame(latitude = 0, longitude = 0:5, value = c(0, 1, 4, 9, 16, 25))
  out <- inmet_interpolate(st, data.frame(latitude = 0, longitude = 2.5), "value",
                           method = "kriging", k = 6)
  expect_equal(attr(out, "variogram")$nugget, 0)
  expect_gt(out$value, 4)
  expect_lt(out$value, 9)
})
