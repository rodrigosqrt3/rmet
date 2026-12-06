daily_rain <- function(years = 40, seed = 1, code = "A001") {
  set.seed(seed)
  n <- 365 * years
  data.frame(station_code = code,
             date = seq(as.Date("1980-01-01"), by = "day", length.out = n),
             precip_mm = stats::rexp(n, 0.2) * (stats::runif(n) < 0.3))
}

test_that("inmet_pot finds declustered peaks above the threshold", {
  x <- data.frame(station_code = "A", date = as.Date("2000-01-01") + 0:29,
                  precip_mm = 0)
  x$precip_mm[c(5, 6, 7, 20)] <- c(10, 30, 20, 15)
  peaks <- inmet_pot(x, "precip_mm", threshold = 5, run = 3)
  expect_equal(peaks$value, c(30, 15))
  expect_equal(peaks$time, as.Date(c("2000-01-06", "2000-01-20")))
  expect_equal(peaks$excess, c(25, 10))
  expect_equal(attr(peaks, "exposure")$threshold, 5)
  expect_equal(attr(peaks, "exposure")$years, 30 / 365.25)
  # separated by more than `run` values below: two clusters
  y <- x
  y$precip_mm[c(5, 6, 7, 20)] <- c(10, 30, 0, 15)
  expect_equal(nrow(inmet_pot(y, threshold = 5, run = 3)), 2)
  y$precip_mm[7] <- 20
  expect_equal(nrow(inmet_pot(y, threshold = 5, run = 3)), 2)
  y$precip_mm[12] <- 40
  expect_equal(nrow(inmet_pot(y, threshold = 5, run = 3)), 3)
  # a gap shorter than `run` joins clusters
  y$precip_mm[10] <- 40
  expect_equal(nrow(inmet_pot(y, threshold = 5, run = 3)), 2)
  expect_equal(nrow(inmet_pot(y, threshold = 5, run = 20)), 1)
})

test_that("the default threshold is a quantile of wet values for rain", {
  x <- daily_rain(5)
  peaks <- inmet_pot(x, probability = 0.9)
  u <- unique(peaks$threshold)
  expect_equal(u, unname(stats::quantile(x$precip_mm[x$precip_mm > 0], 0.9)))
  expect_true(all(peaks$value > u))
  other <- x
  other$temp_c <- stats::rnorm(nrow(x))
  peaks_t <- inmet_pot(other, "temp_c", probability = 0.99)
  expect_equal(unique(peaks_t$threshold), unname(stats::quantile(other$temp_c, 0.99)))
})

test_that("hourly data, flags, minima and stations are handled", {
  time <- seq(as.POSIXct("2001-01-01 01:00:00", tz = "UTC"), by = "hour", length.out = 24 * 60)
  hourly <- rbind(
    data.frame(station_code = "A", datetime = time, temp_dry_c = 20),
    data.frame(station_code = "B", datetime = time, temp_dry_c = 25)
  )
  hourly$temp_dry_c[c(10, 11, 300)] <- c(35, 33, 36)
  hourly$temp_dry_c[hourly$station_code == "B"][5] <- 1
  peaks <- inmet_pot(hourly, "temp_dry_c", threshold = 30)
  expect_equal(peaks$value, c(35, 36))
  expect_s3_class(peaks$time, "POSIXct")
  expect_equal(attr(peaks, "exposure")$station_code, c("A", "B"))
  hourly$temp_dry_c_flag <- NA_character_
  hourly$temp_dry_c_flag[300] <- "spike"
  expect_equal(inmet_pot(hourly, "temp_dry_c", threshold = 30)$value, 35)
  lows <- inmet_pot(hourly, "temp_dry_c", threshold = 10, type = "min")
  expect_equal(lows$value, 1)
  expect_equal(lows$excess, 9)
  expect_equal(lows$threshold, 10)
  expect_equal(attr(lows, "type"), "min")
})

test_that("inmet_pot handles empty and invalid input", {
  expect_equal(nrow(inmet_pot(data.frame())), 0)
  x <- daily_rain(1)
  expect_equal(nrow(inmet_pot(x, threshold = 1e6)), 0)
  expect_equal(nrow(attr(inmet_pot(x, threshold = 1e6), "exposure")), 1)
  all_na <- x
  all_na$precip_mm <- NA_real_
  expect_equal(nrow(attr(inmet_pot(all_na), "exposure")), 0)
  zero <- x
  zero$precip_mm <- 0
  expect_equal(nrow(attr(inmet_pot(zero), "exposure")), 0)
  expect_error(inmet_pot(x, "nothing"), "nothing")
  expect_error(inmet_pot(x, 1), "one column")
  expect_error(inmet_pot(data.frame(precip_mm = 1)), "datetime")
  expect_error(inmet_pot(x, probability = 2), "probability")
  expect_error(inmet_pot(x, threshold = "a"), "threshold")
  expect_error(inmet_pot(x, run = 0), "positive integer")
})

test_that("inmet_gpd_fit recovers the generalized Pareto parameters", {
  set.seed(21)
  gpd <- function(n, sigma, xi) sigma / xi * ((1 - stats::runif(n))^(-xi) - 1)
  fit <- inmet_gpd_fit(gpd(3000, 5, 0.2))
  expect_s3_class(fit, "rmet_gpd")
  expect_equal(unname(fit$par), c(5, 0.2), tolerance = 0.1)
  expect_true(all(diag(fit$vcov) > 0))
  expect_output(print(fit), "GPD fit")
  expo <- inmet_gpd_fit(stats::rexp(500, 0.5), "exponential")
  expect_equal(expo$par[["shape"]], 0)
  expect_equal(expo$par[["scale"]], 2, tolerance = 0.15)
  expect_equal(expo$vcov[2, 2], 0)
  expect_error(inmet_gpd_fit("a"), "numeric")
  expect_error(inmet_gpd_fit(1:5), "At least 10")
  expect_error(inmet_gpd_fit(c(-1, 1:20)), "negative")
  expect_error(inmet_gpd_fit(rep(1, 20)), "identical")
})

test_that("POT return levels match the known distribution", {
  x <- daily_rain(200, seed = 5)
  peaks <- inmet_pot(x, probability = 0.97)
  out <- inmet_pot_return_levels(peaks, c(10, 100))
  truth <- function(T) log(0.3 * 365.25 * T) / 0.2
  expect_equal(out$level, truth(c(10, 100)), tolerance = 0.06)
  expect_true(all(out$lower < out$level & out$level < out$upper))
  expect_equal(out$rate, rep(out$n_peaks[[1]] / (200 * 365 / 365.25), 2), tolerance = 0.01)
  expect_true(abs(out$shape[[1]]) < 0.15)
})

test_that("POT return levels work for minima and several stations", {
  set.seed(6)
  n <- 365 * 40
  temp <- rbind(
    data.frame(station_code = "A", date = as.Date("1980-01-01") + 0:(n - 1),
               temp_min_c = 10 - stats::rexp(n, 0.5)),
    data.frame(station_code = "B", date = as.Date("1980-01-01") + 0:(n - 1),
               temp_min_c = 12 - stats::rexp(n, 0.5))
  )
  peaks <- inmet_pot(temp, "temp_min_c", probability = 0.97, type = "min")
  expect_warning(inmet_pot_return_levels(peaks, 10, min_peaks = 10000), "Not enough")
  out <- inmet_pot_return_levels(peaks, c(5, 50))
  expect_equal(nrow(out), 4)
  expect_true(all(out$lower < out$level & out$level < out$upper))
  # low extremes get lower with the return period
  expect_true(all(out$level[out$return_period == 50] < out$level[out$return_period == 5]))
  expect_true(out$level[out$station_code == "B"][1] > out$level[out$station_code == "A"][1])
})

test_that("inmet_pot_return_levels validates input and handles empty data", {
  x <- daily_rain(40)
  peaks <- inmet_pot(x)
  expect_error(inmet_pot_return_levels(data.frame()), "inmet_pot")
  expect_error(inmet_pot_return_levels(peaks, return_period = 0), "positive")
  expect_error(inmet_pot_return_levels(peaks, min_peaks = 0), "positive integer")
  none <- suppressWarnings(inmet_pot_return_levels(peaks, min_peaks = 1e5))
  expect_equal(nrow(none), 0)
  expo <- inmet_pot_return_levels(peaks, 10, dist = "exponential")
  expect_equal(expo$shape, 0)
  expect_true(is.finite(expo$lower))
})

test_that("peaks need no station column and the GPD likelihood has a floor", {
  x <- daily_rain(5)
  x$station_code <- NULL
  expect_equal(unique(inmet_pot(x)$station_code), "")
  expect_equal(rmet:::.gpd_nll(-1, 0.1, 1:5), 1e10)
  fit <- inmet_gpd_fit(stats::rexp(50))
  fit$converged <- FALSE
  expect_output(print(fit), "did not converge")
})

test_that("stability skips thresholds whose peaks are all equal", {
  days <- seq(as.Date("2000-01-01"), by = "day", length.out = 400)
  x <- data.frame(station_code = "A", date = days,
                  precip_mm = ifelse(seq_along(days) %% 10 == 0, 5, 1))
  expect_equal(nrow(inmet_gpd_stability(x, probabilities = 0.5)), 0)
})

test_that("inmet_gpd_stability tabulates fits over thresholds", {
  x <- daily_rain(60, seed = 8)
  out <- inmet_gpd_stability(x, probabilities = c(0.9, 0.95, 0.98))
  expect_equal(nrow(out), 3)
  expect_true(all(diff(out$threshold) > 0))
  expect_true(all(diff(out$n_peaks) < 0))
  expect_true(all(abs(out$shape) < 0.3))
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  expect_equal(nrow(inmet_gpd_stability(x, probabilities = c(0.9, 0.95), plot = TRUE)), 2)
  expect_equal(nrow(inmet_gpd_stability(x[0, ], probabilities = 0.9, plot = TRUE)), 0)
  expect_error(inmet_gpd_stability(x, probabilities = 1), "between 0 and 1")
  constant <- x
  constant$precip_mm <- 1
  expect_equal(nrow(inmet_gpd_stability(constant, probabilities = 0.9)), 0)
})
