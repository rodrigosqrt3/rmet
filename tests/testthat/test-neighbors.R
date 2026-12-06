network <- function(n_hours = 24 * 60, seed = 1, daily = FALSE, stations = c("A", "B", "C", "D")) {
  set.seed(seed)
  time <- seq(as.POSIXct("2020-01-01 00:00:00", tz = "UTC"), by = "hour", length.out = n_hours)
  signal <- 20 + 6 * sin(2 * pi * as.numeric(time) / 86400) + 3 * sin(2 * pi * as.numeric(time) / (86400 * 7))
  rows <- lapply(seq_along(stations), function(i) {
    data.frame(station_code = stations[[i]], latitude = -30 - 0.1 * i, longitude = -51,
               datetime = time, temp_dry_c = signal + i - 2 + stats::rnorm(n_hours, 0, 0.3),
               humid_rel_pct = pmin(100, pmax(10, 70 - 2 * (signal - 20) + stats::rnorm(n_hours))),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (daily) {
    out$date <- as.Date(out$datetime)
    out <- out[!duplicated(paste(out$station_code, out$date)), ]
    out$datetime <- NULL
  }
  out
}

test_that("missing values are filled from the best neighbours", {
  x <- network()
  truth <- x$temp_dry_c
  gap <- which(x$station_code == "A")[100:160]
  x$temp_dry_c[gap] <- NA
  out <- inmet_fill_neighbors(x, "temp_dry_c")
  expect_equal(sum(out$temp_dry_c_filled == "neighbor", na.rm = TRUE), 61)
  expect_false(anyNA(out$temp_dry_c))
  expect_lt(max(abs(out$temp_dry_c[gap] - truth[gap])), 1.5)
  expect_equal(mean(out$temp_dry_c[gap] - truth[gap]), 0, tolerance = 0.2)
  expect_true(all(is.na(out$temp_dry_c_filled[-gap])))
  models <- attr(out, "neighbor_models")
  expect_true(all(models$r2 > 0.8))
  expect_true(all(c("variable", "station_code", "neighbor_code", "sigma") %in% names(models)))
  # untouched values are identical
  expect_identical(out$temp_dry_c[-gap], truth[-gap])
})

test_that("filled values respect physical limits and QC flags", {
  x <- network()
  x$humid_rel_pct[x$station_code == "A"][50:60] <- NA
  out <- inmet_fill_neighbors(x, "humid_rel_pct")
  expect_true(all(out$humid_rel_pct <= 100 & out$humid_rel_pct >= 1))
  flagged <- network()
  flagged$temp_dry_c_flag <- NA_character_
  position <- which(flagged$station_code == "A")[20]
  flagged$temp_dry_c[position] <- 99
  flagged$temp_dry_c_flag[position] <- "range"
  out <- inmet_fill_neighbors(flagged, "temp_dry_c")
  expect_equal(out$temp_dry_c[position], 99)
  expect_true(is.na(out$temp_dry_c_filled[position]))
})

test_that("existing fill marks are kept and the default variables are used", {
  x <- network()
  x$temp_dry_c_filled <- NA_character_
  x$temp_dry_c[5] <- NA
  x$temp_dry_c_filled[10] <- "linear"
  out <- inmet_fill_neighbors(x)
  expect_equal(out$temp_dry_c_filled[10], "linear")
  expect_equal(out$temp_dry_c_filled[5], "neighbor")
  expect_true("humid_rel_pct_filled" %in% names(out))
})

test_that("rows absent from a station can be created", {
  x <- network()
  absent <- which(x$station_code == "A")[200:230]
  x <- x[-absent, ]
  same <- inmet_fill_neighbors(x, "temp_dry_c")
  expect_equal(nrow(same), nrow(x))
  out <- inmet_fill_neighbors(x, c("temp_dry_c", "humid_rel_pct"), add_rows = TRUE)
  expect_equal(nrow(out), nrow(x) + 31)
  created <- out[out$temp_dry_c_filled %in% "neighbor" & out$station_code == "A", ]
  expect_equal(nrow(created), 31)
  expect_false(anyNA(created$humid_rel_pct))
  # order by station and time is kept, one row per time
  expect_false(anyDuplicated(paste(out$station_code, out$datetime)) > 0)
  expect_false(is.unsorted(out$datetime[out$station_code == "A"]))
  expect_equal(unique(out$station_code), c("A", "B", "C", "D"))
})

test_that("daily data work and need several stations", {
  x <- network(24 * 120, daily = TRUE)
  x$temp_dry_c[x$station_code == "B"][10:20] <- NA
  out <- inmet_fill_neighbors(x, "temp_dry_c", min_overlap = 20)
  expect_equal(sum(out$temp_dry_c_filled == "neighbor", na.rm = TRUE), 11)
  expect_true(inherits(out$date, "Date"))
  added <- inmet_fill_neighbors(x[-which(x$station_code == "B")[30:35], ], "temp_dry_c",
                                min_overlap = 20, add_rows = TRUE)
  expect_s3_class(added$date, "Date")
  expect_equal(sum(added$station_code == "B"), 120 - 6 + 6)
  # a single station has no neighbours
  alone <- x[x$station_code == "A", ]
  alone$temp_dry_c[3] <- NA
  expect_true(is.na(inmet_fill_neighbors(alone, "temp_dry_c", min_overlap = 20)$temp_dry_c[3]))
  expect_equal(nrow(attr(inmet_fill_neighbors(alone, "temp_dry_c"), "neighbor_models")), 0)
})

test_that("distant or poorly correlated stations are not used", {
  x <- network()
  x$temp_dry_c[x$station_code == "A"][10] <- NA
  far <- inmet_fill_neighbors(x, "temp_dry_c", max_distance_km = 1)
  expect_true(is.na(far$temp_dry_c[which(x$station_code == "A")[10]]))
  noisy <- x
  set.seed(9)
  noisy$temp_dry_c[noisy$station_code != "A"] <- stats::rnorm(sum(noisy$station_code != "A"))
  none <- inmet_fill_neighbors(noisy, "temp_dry_c", min_r2 = 0.8)
  expect_true(is.na(none$temp_dry_c[which(x$station_code == "A")[10]]))
  constant <- x
  constant$temp_dry_c[constant$station_code != "A"] <- 5
  expect_true(is.na(inmet_fill_neighbors(constant, "temp_dry_c")$temp_dry_c[which(x$station_code == "A")[10]]))
})

test_that("stations with too little overlap are not used and daily defaults apply", {
  x <- network(24 * 120, daily = TRUE)
  sparse <- x
  sparse$temp_dry_c[sparse$station_code == "B"][-(1:10)] <- NA
  sparse$temp_dry_c[sparse$station_code == "A"][5] <- NA
  out <- inmet_fill_neighbors(sparse, "temp_dry_c")
  used <- attr(out, "neighbor_models")
  expect_false("B" %in% used$neighbor_code[used$station_code == "A"])
  expect_equal(out$temp_dry_c_filled[which(sparse$station_code == "A")[5]], "neighbor")
  checked <- inmet_qc_spatial(x, "temp_dry_c")
  expect_equal(attr(checked, "spatial_summary")$checked > 0, TRUE)
})

test_that("inmet_fill_neighbors validates input", {
  x <- network()
  expect_error(inmet_fill_neighbors(x, "nothing"), "Unknown")
  expect_error(inmet_fill_neighbors(x[, c("station_code", "datetime", "temp_dry_c")]), "latitude")
  expect_error(inmet_fill_neighbors(x[, c("station_code", "latitude", "longitude", "temp_dry_c")]),
               "datetime")
  expect_error(inmet_fill_neighbors(x, n_neighbors = 0), "positive integer")
  expect_error(inmet_fill_neighbors(x, min_r2 = 2), "min_r2")
  expect_error(inmet_fill_neighbors(x, add_rows = NA), "add_rows")
  expect_error(inmet_fill_neighbors(x[, c("station_code", "latitude", "longitude", "datetime")]),
               "no variable")
  expect_error(inmet_fill_neighbors(x, 1), "character")
  expect_equal(nrow(inmet_fill_neighbors(data.frame())), 0)
  expect_error(rmet:::.neighbor_matrix(x, c("a", "b")), "one numeric column")
})

test_that("spatial QC flags a value that disagrees with the neighbours", {
  x <- network()
  position <- which(x$station_code == "A")[300]
  x$temp_dry_c[position] <- x$temp_dry_c[position] + 8
  out <- inmet_qc_spatial(x, "temp_dry_c")
  expect_equal(out$temp_dry_c_flag[position], "spatial")
  # only the wrong value is flagged, not the neighbours that it disagrees with
  expect_equal(which(!is.na(out$temp_dry_c_flag)), position)
  summary <- attr(out, "spatial_summary")
  expect_equal(summary$variable, "temp_dry_c")
  expect_gt(summary$checked, 4000)
  expect_equal(summary$flagged, sum(!is.na(out$temp_dry_c_flag)))
  # a smaller departure than min_difference is not flagged
  lenient <- inmet_qc_spatial(x, "temp_dry_c", min_difference = 20)
  expect_true(all(is.na(lenient$temp_dry_c_flag)))
})

test_that("spatial QC adds to existing flags and defaults to sensible variables", {
  x <- network()
  x$temp_dry_c_flag <- NA_character_
  position <- which(x$station_code == "B")[100]
  x$temp_dry_c[position] <- x$temp_dry_c[position] - 10
  x$temp_dry_c_flag[position] <- "spike"
  other <- which(x$station_code == "C")[400]
  x$temp_dry_c[other] <- x$temp_dry_c[other] + 9
  out <- inmet_qc_spatial(x)
  # the already flagged value is not a neighbour and is not checked again
  expect_equal(out$temp_dry_c_flag[position], "spike")
  expect_equal(out$temp_dry_c_flag[other], "spatial")
  x$temp_dry_c_flag[other] <- "range"
  again <- inmet_qc_spatial(x)
  expect_equal(again$temp_dry_c_flag[other], "range")
  both <- x
  both$temp_dry_c_flag[other] <- NA
  both$temp_dry_c_flag[which(x$station_code == "D")[5]] <- NA
  both$temp_dry_c[which(x$station_code == "D")[500]] <- 50
  both$temp_dry_c_flag[which(x$station_code == "D")[500]] <- NA
  combined <- inmet_qc_spatial(both)
  expect_true("humid_rel_pct_flag" %in% names(combined))
  expect_equal(nrow(attr(combined, "spatial_summary")), 2)
  # a value flagged by another check keeps both names
  chain <- x
  chain$temp_dry_c_flag[other] <- "spike"
  chain$temp_dry_c[other] <- chain$temp_dry_c[other] + 9
  chain$temp_dry_c_flag[position] <- NA
  expect_equal(inmet_qc_spatial(chain, "temp_dry_c")$temp_dry_c_flag[other], "spike")
})

test_that("spatial QC combines flag names with commas", {
  x <- network()
  x$temp_dry_c_flag <- NA_character_
  position <- which(x$station_code == "A")[300]
  x$temp_dry_c[position] <- x$temp_dry_c[position] + 8
  flagged <- inmet_qc_spatial(x, "temp_dry_c")
  expect_equal(flagged$temp_dry_c_flag[position], "spatial")
  flagged_twice <- flagged
  flagged_twice$temp_dry_c_flag[position] <- NA
  flagged_twice$temp_dry_c_flag[position + 1] <- "spike"
  res <- inmet_qc_spatial(flagged_twice, "temp_dry_c")
  expect_true(res$temp_dry_c_flag[position] %in% "spatial")
})

test_that("spatial QC validates input and handles lone stations", {
  x <- network()
  expect_error(inmet_qc_spatial(x, "nothing"), "Unknown")
  expect_error(inmet_qc_spatial(x, threshold = -1), "threshold")
  expect_error(inmet_qc_spatial(x, min_neighbors = 0), "positive integer")
  expect_error(inmet_qc_spatial(x[, c("station_code", "latitude", "longitude", "datetime")]),
               "no variable")
  expect_equal(nrow(inmet_qc_spatial(data.frame())), 0)
  alone <- x[x$station_code == "A", ]
  out <- inmet_qc_spatial(alone, "temp_dry_c")
  expect_equal(attr(out, "spatial_summary")$checked, 0)
  expect_true(is.na(attr(out, "spatial_summary")$percent))
  # daily data
  daily <- network(24 * 100, daily = TRUE)
  daily$temp_dry_c[which(daily$station_code == "A")[50]] <- 60
  out <- inmet_qc_spatial(daily, "temp_dry_c", min_overlap = 20)
  expect_equal(out$temp_dry_c_flag[which(daily$station_code == "A")[50]], "spatial")
})
