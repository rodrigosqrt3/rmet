two_station_zip <- function(cache_dir) {
  other <- sub("A801", "A802", inmet_lines_2019())
  create_mock_zip(
    cache_dir, list(inmet_lines_2019(), other), year = 2019,
    csv_name = c("INMET_S_RS_A801_PORTO ALEGRE_01-01-2019_A_31-12-2019.CSV",
                 "INMET_S_RS_A802_OUTRA_01-01-2019_A_31-12-2019.CSV")
  )
}

test_that("parsed data are cached on first read and reused", {
  cache_dir <- file.path(tempdir(), "pc1")
  two_station_zip(cache_dir)
  withr::defer(unlink(cache_dir, recursive = TRUE))

  first <- inmet_read(2019, dest_dir = cache_dir, quiet = TRUE)
  parsed <- file.path(cache_dir, "2019.parsed")
  expect_true(dir.exists(parsed))
  expect_equal(length(list.files(parsed, pattern = "\\.rds$")), 2)
  expect_true(file.exists(file.path(parsed, "signature")))

  second <- inmet_read(2019, dest_dir = cache_dir, quiet = TRUE)
  expect_identical(second, first)

  # the cache is what is read: the archive is not opened any more
  testthat::local_mocked_bindings(.read_entry_bytes = function(...) stop("archive used"))
  third <- inmet_read(2019, dest_dir = cache_dir, quiet = TRUE)
  expect_identical(third, first)
  one <- inmet_read(2019, stations = "A802", dest_dir = cache_dir, quiet = TRUE)
  expect_equal(unique(one$station_code), "A802")
})

test_that("the cache gives the same result as reading the archive", {
  cache_dir <- file.path(tempdir(), "pc2")
  two_station_zip(cache_dir)
  withr::defer(unlink(cache_dir, recursive = TRUE))
  plain <- inmet_read(2019, dest_dir = cache_dir, quiet = TRUE, parsed_cache = FALSE)
  expect_false(dir.exists(file.path(cache_dir, "2019.parsed")))
  inmet_read(2019, dest_dir = cache_dir, quiet = TRUE)
  cached <- inmet_read(2019, dest_dir = cache_dir, quiet = TRUE)
  expect_identical(cached, plain)
  # filters apply to cached data too
  filtered <- inmet_read(2019, stations = "A801", variables = "precip_mm",
                         tz = "America/Sao_Paulo", dest_dir = cache_dir, quiet = TRUE,
                         drop_empty = FALSE, start_date = "2019-01-01")
  expect_true("precip_mm" %in% names(filtered))
  expect_false("temp_dry_c" %in% names(filtered))
  expect_equal(attr(filtered$datetime, "tzone"), "America/Sao_Paulo")
})

test_that("the option disables the cache", {
  cache_dir <- file.path(tempdir(), "pc3")
  two_station_zip(cache_dir)
  withr::defer(unlink(cache_dir, recursive = TRUE))
  withr::local_options(rmet.parsed_cache = FALSE)
  inmet_read(2019, dest_dir = cache_dir, quiet = TRUE)
  expect_false(dir.exists(file.path(cache_dir, "2019.parsed")))
  expect_error(inmet_read(2019, dest_dir = cache_dir, parsed_cache = NA), "parsed_cache")
})

test_that("a changed archive discards the cache", {
  cache_dir <- file.path(tempdir(), "pc4")
  two_station_zip(cache_dir)
  withr::defer(unlink(cache_dir, recursive = TRUE))
  inmet_read(2019, dest_dir = cache_dir, quiet = TRUE)
  stale <- file.path(cache_dir, "2019.parsed", "stale.rds")
  saveRDS(1, stale)

  # a new archive version with only one station (built elsewhere: the helper
  # would also delete the parsed data)
  other <- file.path(tempdir(), "pc4-new")
  withr::defer(unlink(other, recursive = TRUE))
  create_mock_zip(other, list(inmet_lines_2019()), year = 2019,
                  csv_name = "INMET_S_RS_A801_PORTO ALEGRE_01-01-2019_A_31-12-2019.CSV")
  Sys.sleep(1.1)
  file.copy(file.path(other, "2019.zip"), file.path(cache_dir, "2019.zip"), overwrite = TRUE)
  expect_true(file.exists(stale))
  out <- inmet_read(2019, dest_dir = cache_dir, quiet = TRUE)
  expect_equal(unique(out$station_code), "A801")
  expect_false(file.exists(stale))
  expect_equal(length(list.files(file.path(cache_dir, "2019.parsed"), pattern = "\\.rds$")), 1)
})

test_that("damaged or old cache files are ignored", {
  cache_dir <- file.path(tempdir(), "pc5")
  two_station_zip(cache_dir)
  withr::defer(unlink(cache_dir, recursive = TRUE))
  reference <- inmet_read(2019, dest_dir = cache_dir, quiet = TRUE)
  files <- list.files(file.path(cache_dir, "2019.parsed"), pattern = "\\.rds$", full.names = TRUE)

  writeBin(as.raw(1:10), files[[1]])
  expect_identical(inmet_read(2019, dest_dir = cache_dir, quiet = TRUE), reference)
  # the damaged file was replaced by a good one
  expect_true(is.list(readRDS(files[[1]])))

  saveRDS(list(version = 0L), files[[2]])
  expect_identical(inmet_read(2019, dest_dir = cache_dir, quiet = TRUE), reference)
  saveRDS("not a list", files[[2]])
  expect_identical(inmet_read(2019, dest_dir = cache_dir, quiet = TRUE), reference)
})

test_that("files without data are cached as empty", {
  cache_dir <- file.path(tempdir(), "pc6")
  create_mock_inmet_allna(cache_dir, year = 2020)
  withr::defer(unlink(cache_dir, recursive = TRUE))
  first <- suppressWarnings(inmet_read(2020, dest_dir = cache_dir, quiet = TRUE))
  second <- suppressWarnings(inmet_read(2020, dest_dir = cache_dir, quiet = TRUE))
  expect_identical(second, first)
  empty <- suppressWarnings(inmet_read(2020, dest_dir = cache_dir, quiet = TRUE,
                                       drop_empty = FALSE))
  expect_equal(nrow(empty), 2)
})

test_that("files with a header and no rows are cached as empty", {
  cache_dir <- file.path(tempdir(), "pc6b")
  header_only <- inmet_lines_2019()[1:9]
  create_mock_zip(cache_dir, list(header_only, inmet_lines_2019()), year = 2019,
                  csv_name = c("INMET_S_RS_A801_PORTO ALEGRE_01-01-2019_A_31-12-2019.CSV",
                               "INMET_S_RS_A802_OUTRA_01-01-2019_A_31-12-2019.CSV"))
  withr::defer(unlink(cache_dir, recursive = TRUE))
  first <- inmet_read(2019, dest_dir = cache_dir, quiet = TRUE)
  second <- inmet_read(2019, dest_dir = cache_dir, quiet = TRUE)
  expect_identical(second, first)
  stored <- lapply(list.files(file.path(cache_dir, "2019.parsed"), pattern = "\\.rds$",
                              full.names = TRUE), readRDS)
  expect_true(any(vapply(stored, function(s) isTRUE(s$empty), logical(1))))
})

test_that("reading works when the cache cannot be written", {
  cache_dir <- file.path(tempdir(), "pc7")
  two_station_zip(cache_dir)
  withr::defer(unlink(cache_dir, recursive = TRUE))
  # a plain file where the cache directory should be
  writeLines("x", file.path(cache_dir, "2019.parsed"))
  out <- inmet_read(2019, dest_dir = cache_dir, quiet = TRUE)
  expect_equal(sort(unique(out$station_code)), c("A801", "A802"))

  unlink(file.path(cache_dir, "2019.parsed"))
  cache <- rmet:::.parsed_cache_open(file.path(cache_dir, "2019.zip"))
  testthat::local_mocked_bindings(gzfile = function(...) stop("disk full"), .package = "base")
  expect_false(suppressWarnings(rmet:::.parsed_cache_put(cache, 1L, NULL)))
  expect_false(file.exists(paste0(rmet:::.parsed_cache_file(cache, 1L), ".tmp")))
})

test_that("inmet_cache_clear removes the parsed data", {
  cache_dir <- file.path(tempdir(), "pc8")
  two_station_zip(cache_dir)
  withr::defer(unlink(cache_dir, recursive = TRUE))
  inmet_read(2019, dest_dir = cache_dir, quiet = TRUE)
  expect_message(inmet_cache_clear(2019, dest_dir = cache_dir, ask = FALSE), "parsed data")
  expect_false(dir.exists(file.path(cache_dir, "2019.parsed")))

  two_station_zip(cache_dir)
  inmet_read(2019, dest_dir = cache_dir, quiet = TRUE)
  expect_message(inmet_cache_clear(dest_dir = cache_dir, ask = FALSE), "Deleted parsed")
  expect_false(dir.exists(file.path(cache_dir, "2019.parsed")))
  # only parsed data left
  dir.create(file.path(cache_dir, "2018.parsed"))
  expect_message(inmet_cache_clear(dest_dir = cache_dir, ask = FALSE), "1 year")
})
