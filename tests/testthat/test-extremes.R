hourly_rain <- function(years = 2001:2003, code = "A001") {
  time <- seq(as.POSIXct(paste0(min(years), "-01-01 01:00:00"), tz = "UTC"),
              as.POSIXct(paste0(max(years) + 1, "-01-01 00:00:00"), tz = "UTC"), by = "hour")
  data.frame(station_code = code, datetime = time, precip_mm = 0)
}

test_that("GEV quantile and cdf are inverse and handle the Gumbel limit", {
  p <- c(0.1, 0.5, 0.9, 0.99)
  for (xi in c(-0.2, 0, 1e-10, 0.3)) {
    q <- vapply(p, rmet:::.gev_quantile, numeric(1), mu = 10, sigma = 2, xi = xi)
    expect_equal(rmet:::.gev_cdf(q, 10, 2, xi), p, tolerance = 1e-6)
  }
  expect_equal(rmet:::.gev_quantile(exp(-1), 10, 2, 0), 10)
})

test_that("inmet_gev_fit recovers known parameters", {
  set.seed(11)
  x <- rmet_rgev(400, loc = 50, scale = 10, shape = 0.15)
  for (method in c("ml", "lmom")) {
    fit <- inmet_gev_fit(x, method)
    expect_s3_class(fit, "rmet_gev")
    expect_equal(unname(fit$par), c(50, 10, 0.15), tolerance = 0.15)
  }
  fit <- inmet_gev_fit(x)
  expect_true(all(diag(fit$vcov) > 0))
  expect_true(fit$converged)
  expect_output(print(fit), "GEV fit")
})

test_that("the shape test tells Gumbel from heavy tails", {
  set.seed(5)
  gumbel <- inmet_gev_fit(rmet_rgev(300, 30, 5, 0))
  heavy <- inmet_gev_fit(rmet_rgev(300, 30, 5, 0.3))
  expect_gt(gumbel$shape_pvalue, 0.01)
  expect_lt(heavy$shape_pvalue, 0.01)
  fixed <- inmet_gev_fit(rmet_rgev(100, 30, 5, 0), dist = "gumbel")
  expect_equal(fixed$par[["shape"]], 0)
  expect_true(is.na(inmet_gev_fit(rmet_rgev(50, 3, 1, 0), "lmom")$shape_pvalue))
})

test_that("gml pulls the shape towards zero in short records", {
  set.seed(8)
  x <- rmet_rgev(15, 50, 10, 0.4)
  expect_lt(abs(inmet_gev_fit(x, "gml")$par[["shape"]]), 0.5)
})

test_that("the gml prior matches Martins and Stedinger (2000)", {
  # their prior is Beta(6, 9) on k in (-0.5, 0.5) with E[k] = -0.10, where k
  # = -xi (Hosking). In xi: mean +0.10, sd 0.122, mode 0.5 - 5/13 = 0.1154.
  dens <- function(xi) exp(-vapply(xi, rmet:::.gev_penalty, 0))
  grid <- seq(-0.499, 0.499, length.out = 4001)
  w <- dens(grid)
  w <- w / sum(w)
  expect_equal(sum(w * grid), 0.10, tolerance = 1e-3)
  # the paper rounds the exact sd sqrt(54 / (225 * 16)) = 0.1225 to 0.122
  expect_equal(sqrt(sum(w * grid^2) - sum(w * grid)^2), 0.1225, tolerance = 1e-2)
  expect_lt(abs(grid[which.max(w)] - (0.5 - 5 / 13)), 1e-3)
  # heavier tails (positive xi) are favoured over the bounded type
  expect_lt(rmet:::.gev_penalty(0.1), rmet:::.gev_penalty(-0.1))
})

test_that("L-moment estimates reproduce the sample L-skewness exactly", {
  for (seed in 1:5) {
    set.seed(seed)
    x <- rmet_rgev(200, 50, 10, c(-0.3, -0.1, 0.1, 0.3, 0.45)[[seed]])
    fit <- inmet_gev_fit(x, "lmom")
    k <- -fit$par[["shape"]]
    skew <- 2 * (1 - 3^-k) / (1 - 2^-k) - 3
    expect_equal(skew, rmet:::.lmoments(x)[["t3"]], tolerance = 1e-9)
  }
})

test_that("distribution helpers cover the edges of the support", {
  expect_equal(rmet:::.gev_cdf(c(-5, 100), 0, 1, 0.5), c(0, exp(-(1 + 0.5 * 100)^-2)))
  expect_equal(rmet:::.gev_cdf(c(-5, 100), 0, 1, -0.5), c(exp(-(1 - 0.5 * -5)^2), 1))
  expect_equal(rmet:::.gev_cdf(c(-5, 100), 0, 1, -0.5)[2], 1)
  expect_equal(rmet:::.gev_nll(0, -1, 0, 1:3), 1e10)
  expect_equal(rmet:::.gev_nll(0, 1, 0.5, c(-10, 1)), 1e10)
  expect_equal(rmet:::.gev_penalty(0.6), 1e10)
})

test_that("L-moment estimation covers its special cases", {
  # a Gumbel sample has L-skewness 0.1699: the shape is zero
  testthat::local_mocked_bindings(
    .lmoments = function(x) c(l1 = 10, l2 = 2, t3 = 2 * log(3) / log(2) - 3)
  )
  fit <- rmet:::.gev_lmom(c(1, 2, 3))
  expect_equal(fit[["xi"]], 0)
  expect_equal(fit[["sigma"]], 2 / log(2))
})

test_that("L-moment fits work for Gumbel and fall back when they are invalid", {
  set.seed(31)
  x <- rmet_rgev(60, 30, 5, 0)
  fit <- inmet_gev_fit(x, "lmom", "gumbel")
  expect_equal(fit$par[["shape"]], 0)
  expect_equal(fit$par[["scale"]], 5, tolerance = 0.3)
  testthat::local_mocked_bindings(.gev_lmom = function(x) c(mu = NA, sigma = NA, xi = NA))
  fallback <- inmet_gev_fit(x, "lmom")
  expect_equal(fallback$par[["scale"]], 5, tolerance = 0.4)
  # an invalid start (points outside its support) restarts from the Gumbel moments
  testthat::local_mocked_bindings(.gev_lmom = function(x) c(mu = 1000, sigma = 1, xi = 0.5))
  restarted <- inmet_gev_fit(x, "ml")
  expect_equal(restarted$par[["loc"]], 30, tolerance = 0.2)
})

test_that("printing warns about fits that did not converge", {
  set.seed(32)
  fit <- inmet_gev_fit(rmet_rgev(30, 3, 1, 0.1))
  fit$converged <- FALSE
  expect_output(print(fit), "did not converge")
})

test_that("profile intervals work for gml fits and without a covariance", {
  set.seed(33)
  fit <- inmet_gev_fit(rmet_rgev(40, 50, 10, 0.1), method = "gml")
  profile <- inmet_return_level(fit, 50, ci = "profile")
  expect_true(profile$lower < profile$level && profile$level < profile$upper)
  fit$vcov[] <- NA_real_
  blind <- inmet_return_level(fit, 50, ci = "profile")
  expect_true(blind$lower < blind$level)
})

test_that("maxima need no station column and skip missing times", {
  x <- hourly_rain(2001)
  x$station_code <- NULL
  x$precip_mm[500] <- 12
  out <- inmet_annual_maxima(x, min_valid = 0, tz = "UTC")
  expect_equal(out$station_code, "")
  expect_equal(out$value, 12)
  y <- hourly_rain(2001)
  y$datetime[] <- NA
  expect_equal(nrow(inmet_annual_maxima(y, min_valid = 0, tz = "UTC")), 0)
})

test_that("inmet_gev_fit validates input", {
  expect_error(inmet_gev_fit("a"), "numeric")
  expect_error(inmet_gev_fit(1:3), "At least 5")
  expect_error(inmet_gev_fit(rep(2, 10)), "identical")
  expect_equal(unname(inmet_gev_fit(c(NA, rmet_rgev(30, 5, 1, 0), Inf))$n), 30)
})

test_that("return levels increase with period and intervals are ordered", {
  set.seed(2)
  fit <- inmet_gev_fit(rmet_rgev(60, 80, 15, 0.1))
  delta <- inmet_return_level(fit, c(10, 50, 100))
  expect_true(all(diff(delta$level) > 0))
  expect_true(all(delta$lower < delta$level & delta$level < delta$upper))
  profile <- inmet_return_level(fit, c(10, 100), ci = "profile")
  expect_true(all(profile$lower < profile$level & profile$level < profile$upper))
  # profile intervals are skewed to the right for a heavy tail
  expect_gt(profile$upper[[2]] - profile$level[[2]], profile$level[[2]] - profile$lower[[2]])
  none <- inmet_return_level(fit, 20, ci = "none")
  expect_true(is.na(none$lower))
  lmom <- inmet_return_level(inmet_gev_fit(fit$x, "lmom"), 20)
  expect_true(is.na(lmom$lower))
  expect_error(inmet_return_level(1), "inmet_gev_fit")
  expect_error(inmet_return_level(fit, 1), "greater than 1")
})

test_that("the delta method interval is close to the profile one for Gumbel fits", {
  set.seed(4)
  fit <- inmet_gev_fit(rmet_rgev(200, 30, 5, 0), dist = "gumbel")
  delta <- inmet_return_level(fit, 20)
  profile <- inmet_return_level(fit, 20, ci = "profile")
  expect_equal(delta$lower, profile$lower, tolerance = 0.03)
  expect_equal(delta$upper, profile$upper, tolerance = 0.03)
})

test_that("rmet_rgev validates its arguments", {
  expect_length(rmet_rgev(7), 7)
  expect_error(rmet_rgev(5, scale = -1), "scale")
  expect_error(rmet_rgev(5, scale = 0), "positive")
  expect_error(rmet_rgev(0), "positive integer")
})

test_that("annual maxima of precipitation use sliding sums", {
  x <- hourly_rain(2001:2002)
  hit <- function(when, v) x$precip_mm[x$datetime == as.POSIXct(when, tz = "UTC")] <<- v
  hit("2001-03-10 12:00:00", 10)
  hit("2001-03-10 13:00:00", 20)
  hit("2001-07-01 05:00:00", 25)
  hit("2002-12-31 22:00:00", 3)
  one <- inmet_annual_maxima(x, "precip_mm", 1, min_valid = 0, tz = "UTC")
  expect_equal(one$value, c(25, 3))
  expect_equal(one$block, c(2001L, 2002L))
  expect_equal(one$date[[1]], as.Date("2001-07-01"))
  two <- inmet_annual_maxima(x, "precip_mm", 2, min_valid = 0, tz = "UTC")
  expect_equal(two$value[[1]], 30)
  expect_equal(attr(two, "duration"), 2)
  three <- inmet_annual_maxima(x, "precip_mm", 3, min_valid = 0, tz = "UTC")
  expect_equal(three$value[[1]], 30)
})

test_that("a window assigned to the local year uses the middle of the hour", {
  x <- hourly_rain(2001:2002)
  # 02:00 UTC on 1 Jan is 23:00 on 31 Dec in Brasilia: it belongs to 2001
  x$precip_mm[x$datetime == as.POSIXct("2002-01-01 02:00:00", tz = "UTC")] <- 40
  out <- inmet_annual_maxima(x, "precip_mm", min_valid = 0, tz = "America/Sao_Paulo")
  expect_equal(out$value[out$block == 2001], 40)
})

test_that("incomplete blocks are dropped and flagged values ignored", {
  x <- hourly_rain(2001:2002)
  x$precip_mm[x$datetime < as.POSIXct("2002-01-01", tz = "UTC") &
                x$datetime > as.POSIXct("2001-02-01", tz = "UTC")] <- NA
  out <- inmet_annual_maxima(x, "precip_mm", tz = "UTC", min_valid = 0.8)
  expect_equal(out$block, 2002L)
  # windows crossing missing values are not used
  y <- hourly_rain(2001)
  y$precip_mm[100] <- 50
  y$precip_mm[c(99, 101)] <- NA
  expect_equal(inmet_annual_maxima(y, "precip_mm", 2, tz = "UTC", min_valid = 0)$value, 0)
  y$precip_mm_flag <- NA_character_
  y$precip_mm_flag[100] <- "range"
  expect_equal(inmet_annual_maxima(y, "precip_mm", 1, tz = "UTC", min_valid = 0)$value, 0)
})

test_that("minima, other variables and hydrological years work", {
  x <- hourly_rain(2001:2002)
  x$temp_dry_c <- 20
  x$temp_dry_c[x$datetime == as.POSIXct("2001-11-05 03:00:00", tz = "UTC")] <- 2
  lo <- inmet_annual_maxima(x, "temp_dry_c", type = "min", min_valid = 0, tz = "UTC")
  expect_equal(lo$value[[1]], 2)
  hy <- inmet_annual_maxima(x, "temp_dry_c", type = "min", min_valid = 0, tz = "UTC",
                            start_month = 10)
  expect_equal(hy$block[[1]], 2000L)
  expect_equal(hy$value[hy$block == 2001], 2)
  expect_equal(attr(lo, "type"), "min")
})

test_that("daily data give maxima per station", {
  days <- seq(as.Date("2001-01-01"), as.Date("2002-12-31"), by = "day")
  daily <- rbind(
    data.frame(station_code = "A001", date = days, precip_mm = 1),
    data.frame(station_code = "B002", date = days, precip_mm = 2)
  )
  daily$precip_mm[daily$station_code == "A001" & daily$date == as.Date("2001-05-05")] <- 30
  out <- inmet_annual_maxima(daily, "precip_mm", min_valid = 0.9)
  expect_equal(out$value, c(30, 1, 2, 2))
  expect_equal(out$station_code, c("A001", "A001", "B002", "B002"))
  three <- inmet_annual_maxima(daily, "precip_mm", duration = 3, min_valid = 0.9)
  expect_equal(three$value[[1]], 32)
})

test_that("inmet_annual_maxima validates its input", {
  x <- hourly_rain(2001)
  expect_error(inmet_annual_maxima(x, "nothing"), "nothing")
  expect_error(inmet_annual_maxima(x, 1), "one column")
  expect_error(inmet_annual_maxima(x, start_month = 13), "between 1 and 12")
  expect_error(inmet_annual_maxima(x, duration = 0), "positive integer")
  expect_error(inmet_annual_maxima(data.frame(precip_mm = 1)), "datetime")
  expect_equal(nrow(inmet_annual_maxima(data.frame())), 0)
  expect_equal(nrow(inmet_annual_maxima(hourly_rain(2001)[0, ], tz = "UTC")), 0)
  all_missing <- hourly_rain(2001)
  all_missing$precip_mm <- NA_real_
  expect_equal(nrow(inmet_annual_maxima(all_missing, tz = "UTC", min_valid = 0)), 0)
})

test_that("inmet_return_levels fits each station and skips short records", {
  set.seed(9)
  maxima <- rbind(
    data.frame(station_code = "A001", block = 1:30, value = rmet_rgev(30, 60, 12, 0.1)),
    data.frame(station_code = "B002", block = 1:30, value = rmet_rgev(30, 90, 20, 0.1)),
    data.frame(station_code = "C003", block = 1:5, value = rmet_rgev(5, 60, 12, 0.1))
  )
  expect_warning(out <- inmet_return_levels(maxima, c(10, 50)), "C003")
  expect_equal(unique(out$station_code), c("A001", "B002"))
  expect_equal(nrow(out), 4)
  expect_true(all(c("loc", "scale", "shape", "level", "lower", "upper") %in% names(out)))
  expect_true(all(out$level[out$station_code == "B002"] > out$level[out$station_code == "A001"]))
  expect_equal(nrow(suppressWarnings(inmet_return_levels(maxima[0, ]))), 0)
  expect_equal(nrow(suppressWarnings(inmet_return_levels(maxima[maxima$station_code == "C003", ]))), 0)
  expect_error(inmet_return_levels(1), "data frame")
  # without station column
  plain <- inmet_return_levels(maxima[1:30, c("block", "value")], 10, ci = "none")
  expect_equal(plain$station_code, "")
})

test_that("inmet_return_levels accepts hourly data", {
  set.seed(12)
  x <- hourly_rain(2001:2020)
  x$precip_mm <- stats::rexp(nrow(x), 3) * (stats::runif(nrow(x)) < 0.05)
  out <- inmet_return_levels(x, 10, tz = "UTC", min_blocks = 10, variable = "precip_mm",
                             duration = 3, min_valid = 0)
  expect_equal(nrow(out), 1)
  expect_true(out$level > 0)
})

test_that("inmet_idf gives depths that grow with duration", {
  set.seed(13)
  x <- hourly_rain(2001:2020)
  x$precip_mm <- stats::rexp(nrow(x), 2) * (stats::runif(nrow(x)) < 0.1)
  idf <- inmet_idf(x, durations = c(1, 3, 6, 24), return_period = c(10, 50), tz = "UTC",
                   min_valid = 0, min_blocks = 10)
  expect_equal(nrow(idf), 8)
  expect_equal(idf$intensity_mm_h, idf$depth_mm / idf$duration_h)
  by_period <- split(idf, idf$return_period)
  for (p in by_period) expect_false(is.unsorted(p$depth_mm))
  expect_true(all(idf$depth_mm[idf$return_period == 50] > idf$depth_mm[idf$return_period == 10]))
  free <- inmet_idf(x, durations = c(1, 3), return_period = 10, tz = "UTC", min_valid = 0,
                    min_blocks = 10, monotone = FALSE, method = "lmom", dist = "gev")
  expect_equal(nrow(free), 2)
  expect_equal(nrow(inmet_idf(x, 1, 10, tz = "UTC", min_blocks = 100)), 0)
  expect_error(inmet_idf(x, durations = 0.5), "whole numbers")
})
