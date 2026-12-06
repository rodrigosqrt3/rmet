skip_if_not_installed("nanoparquet")

parquet_setup <- function() {
  cache <- withr::local_tempdir(.local_envir = parent.frame())
  create_mock_inmet_data(cache, 2020)
  cache
}

test_that("a year exported to Parquet reads back exactly like inmet_read()", {
  cache <- parquet_setup()
  res <- inmet_export_parquet(2020, dest_dir = cache, quiet = TRUE)
  expect_equal(res$status, "written")
  expect_equal(res$year, 2020)
  expect_true(file.exists(file.path(cache, "parquet", "year=2020", "part-0.parquet")))
  expect_gt(res$rows, 0)

  direct <- inmet_read(2020, dest_dir = cache, quiet = TRUE)
  back <- inmet_read_parquet(2020, path = file.path(cache, "parquet"), quiet = TRUE)
  expect_s3_class(back, "rmet_hourly")
  expect_equal(as.data.frame(back), as.data.frame(direct), ignore_attr = TRUE)
  expect_equal(attr(back$datetime, "tzone"), "UTC")
})

test_that("exporting again skips up-to-date years and rewrites on request or change", {
  cache <- parquet_setup()
  inmet_export_parquet(2020, dest_dir = cache, quiet = TRUE)
  expect_message(second <- inmet_export_parquet(2020, dest_dir = cache), "up to date")
  expect_equal(second$status, "up to date")
  expect_equal(second$rows, 3)
  expect_equal(inmet_export_parquet(2020, dest_dir = cache, overwrite = TRUE, quiet = TRUE)$status,
               "written")
  # other options mean another file
  expect_equal(inmet_export_parquet(2020, dest_dir = cache, drop_empty = FALSE, quiet = TRUE)$status,
               "written")
  expect_equal(inmet_export_parquet(2020, dest_dir = cache, drop_empty = FALSE, quiet = TRUE)$status,
               "up to date")
  expect_message(inmet_export_parquet(2020, dest_dir = cache, overwrite = TRUE), "rows written")
  # a changed archive is exported again
  Sys.sleep(1.1)
  other <- withr::local_tempdir()
  create_mock_inmet_data(other, 2020)
  file.copy(file.path(other, "2020.zip"), file.path(cache, "2020.zip"), overwrite = TRUE)
  expect_equal(inmet_export_parquet(2020, dest_dir = cache, drop_empty = FALSE, quiet = TRUE)$status,
               "written")
  # a damaged file is simply written again
  writeLines("not parquet", file.path(cache, "parquet", "year=2020", "part-0.parquet"))
  expect_equal(inmet_export_parquet(2020, dest_dir = cache, quiet = TRUE)$status, "written")
})

test_that("Parquet reading filters stations, columns, dates and time zone", {
  cache <- parquet_setup()
  path <- file.path(cache, "parquet")
  inmet_export_parquet(2020, dest_dir = cache, quiet = TRUE)

  one <- inmet_read_parquet(2020, stations = "a801", path = path, quiet = TRUE)
  expect_equal(unique(one$station_code), "A801")
  expect_warning(none <- inmet_read_parquet(2020, stations = "ZZZZ", path = path, quiet = TRUE),
                 "not found: ZZZZ")
  expect_equal(nrow(none), 0)

  few <- inmet_read_parquet(2020, variables = c("temp_dry_c", "precip_mm"), path = path, quiet = TRUE)
  expect_true(all(c("station_code", "datetime", "temp_dry_c", "precip_mm") %in% names(few)))
  expect_false("pressure_station_hpa" %in% names(few))
  expect_warning(inmet_read_parquet(2020, variables = c("temp_dry_c", "nope"), path = path, quiet = TRUE),
                 "Unknown variables ignored: nope")

  day <- inmet_read_parquet(2020, start_date = "2020-09-26", end_date = "2020-09-26",
                            path = path, quiet = TRUE)
  expect_true(all(as.Date(day$datetime, tz = "UTC") == as.Date("2020-09-26")))
  early <- inmet_read_parquet(2020, end_date = "2020-09-25", path = path, quiet = TRUE)
  expect_lt(nrow(early), nrow(one))

  local <- inmet_read_parquet(2020, tz = "America/Sao_Paulo", path = path, quiet = TRUE)
  expect_equal(attr(local$datetime, "tzone"), "America/Sao_Paulo")
  expect_equal(as.numeric(local$datetime), as.numeric(one$datetime))
  expect_message(inmet_read_parquet(2020, path = path), "Reading year 2020")
})

test_that("two years are combined and the errors are clear", {
  cache <- parquet_setup()
  path <- file.path(cache, "parquet")
  expect_error(inmet_read_parquet(2020, path = path, quiet = TRUE), "inmet_export_parquet")
  expect_error(inmet_export_parquet(2019, dest_dir = cache, quiet = TRUE), "inmet_download")
  inmet_export_parquet(2020, dest_dir = cache, quiet = TRUE)
  expect_error(inmet_read_parquet(c(2020, 2021), path = path, quiet = TRUE), "year 2021")

  expect_error(inmet_export_parquet(2020, dest_dir = cache, path = "", quiet = TRUE), "`path`")
  expect_error(inmet_read_parquet(2020, path = NA_character_), "`path`")
  expect_error(inmet_export_parquet(2020, dest_dir = cache, compression = "rar"), "arg")
  blocked <- file.path(cache, "blocked")
  writeLines("a file", blocked)
  expect_error(inmet_export_parquet(2020, dest_dir = cache, path = file.path(blocked, "x"),
                                    quiet = TRUE), "Could not create")
})

test_that("a missing nanoparquet package gives an install hint", {
  local_mocked_bindings(.has_package = function(package) FALSE)
  expect_error(inmet_export_parquet(2020, dest_dir = tempdir()), "nanoparquet")
  expect_error(inmet_read_parquet(2020), "nanoparquet")
})
