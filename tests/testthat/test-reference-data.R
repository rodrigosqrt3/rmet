fake_fetch <- function(source) {
  function(url, destfile, ...) {
    file.copy(source, destfile, overwrite = TRUE)
  }
}

normals_xlsx <- function(path, header = TRUE, ncols = 16) {
  months <- c("Janeiro", "Fevereiro", "Marco", "Abril", "Maio", "Junho", "Julho",
              "Agosto", "Setembro", "Outubro", "Novembro", "Dezembro", "Ano")
  sheet <- matrix(NA_character_, 6, 16)
  sheet[1, 1] <- "Normais Climatologicas 1991-2020"
  if (header) {
    sheet[3, ] <- c("Codigo", "Nome", "UF", months)
  } else {
    sheet[3, 1:3] <- c("Codigo", "Nome", "UF")
  }
  sheet[4, ] <- c("A801", "PORTO ALEGRE", "RS", as.character(101:112), "1200,5")
  sheet[5, ] <- c("A701", "SAO PAULO", "SP", as.character(c(5, rep(6, 11))), "80")
  sheet[6, 1:3] <- c(NA, "linha de rodape", NA)
  sheet <- sheet[, seq_len(ncols), drop = FALSE]
  openxlsx::write.xlsx(as.data.frame(sheet), path, colNames = FALSE)
  path
}

test_that(".fetch_file keeps only valid downloads", {
  src <- tempfile(fileext = ".txt")
  writeLines("conteudo", src)
  url <- paste0("file:///", gsub("\\\\", "/", src))
  dest <- tempfile()
  expect_true(.fetch_file(url, dest, referer = "https://example.org"))
  expect_equal(readLines(dest), "conteudo")
  expect_false(file.exists(paste0(dest, ".part")))

  rejected <- tempfile()
  expect_false(.fetch_file(url, rejected, valid = function(path) FALSE))
  expect_false(file.exists(rejected))
  expect_false(file.exists(paste0(rejected, ".part")))

  missing <- tempfile()
  expect_false(.fetch_file("file:///no/such/file.txt", missing))
  expect_false(file.exists(missing))
})

test_that("official normals are downloaded once, cached and parsed", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("openxlsx")
  src <- normals_xlsx(tempfile(fileext = ".xlsx"))
  dir <- withr::local_tempdir()
  calls <- 0
  local_mocked_bindings(.fetch_file = function(url, destfile, ...) {
    calls <<- calls + 1
    expect_match(url, "Normal-Climatologica-PREC.xlsx$")
    file.copy(src, destfile, overwrite = TRUE)
  })
  expect_message(rain <- inmet_official_normals("precip", dest_dir = dir),
                 "Downloading")
  expect_equal(nrow(rain), 2)
  expect_equal(rain$station_code, c("A801", "A701"))
  expect_equal(rain$state, c("RS", "SP"))
  expect_equal(rain$m03[[1]], 103)
  expect_equal(rain$annual[[1]], 1200.5)            # decimal comma
  expect_equal(attr(rain, "period"), "1991-2020")
  expect_named(rain, c("station_code", "station_name", "state",
                       sprintf("m%02d", 1:12), "annual"))
  inmet_official_normals("precip", dest_dir = dir, quiet = TRUE)
  expect_equal(calls, 1)                            # cached
  inmet_official_normals("precip", dest_dir = dir, refresh = TRUE, quiet = TRUE)
  expect_equal(calls, 2)
})

test_that("official normals fail clearly", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("openxlsx")
  dir <- withr::local_tempdir()
  local_mocked_bindings(.fetch_file = function(...) FALSE)
  expect_error(inmet_official_normals(dest_dir = dir, quiet = TRUE), "could not be downloaded")

  no_header <- normals_xlsx(tempfile(fileext = ".xlsx"), header = FALSE)
  local_mocked_bindings(.fetch_file = fake_fetch(no_header))
  expect_error(inmet_official_normals("temp_mean", dest_dir = dir, quiet = TRUE),
               "expected layout")
  narrow <- normals_xlsx(tempfile(fileext = ".xlsx"), ncols = 10)
  local_mocked_bindings(.fetch_file = fake_fetch(narrow))
  expect_error(inmet_official_normals("humid_rel", dest_dir = dir, quiet = TRUE),
               "expected layout")

  expect_error(inmet_official_normals("nope"), "should be one of")
  expect_error(inmet_official_normals(refresh = NA), "refresh")
  local_mocked_bindings(requireNamespace = function(...) FALSE, .package = "base")
  expect_error(inmet_official_normals(), "readxl")
})

make_grid <- function(path) {
  r <- terra::rast(nrows = 10, ncols = 10, xmin = -50, xmax = -40, ymin = -10,
                   ymax = 0, crs = "EPSG:4326")
  terra::values(r) <- seq_len(100)
  r[terra::cellFromRowCol(r, 5, 5)] <- NA          # a masked water cell
  r[terra::cellFromRowCol(r, 9, 9)] <- NA          # a masked block (2 rings away)
  for (i in 7:10) for (j in 7:10) r[terra::cellFromRowCol(r, i, j)] <- NA
  terra::writeRaster(r, path, overwrite = TRUE)
  path
}

test_that("the evapotranspiration maps are cached and sampled at points", {
  skip_if_not_installed("terra")
  src <- make_grid(tempfile(fileext = ".tif"))
  dir <- withr::local_tempdir()
  seen <- character()
  local_mocked_bindings(.fetch_file = function(url, destfile, ...) {
    expect_match(url, "^https://zenodo.org/records/3946836/files/.*\\.tif\\?download=1$")
    seen <<- c(seen, basename(destfile))
    file.copy(src, destfile)
  })
  expect_message(g <- inmet_et0_grid(dest_dir = dir), "Downloading")
  expect_s4_class(g, "SpatRaster")
  inmet_et0_grid("jan", dest_dir = dir, quiet = TRUE)
  inmet_et0_grid("dec", dest_dir = dir, quiet = TRUE)
  inmet_et0_grid("dec", dest_dir = dir, quiet = TRUE)         # cached
  expect_equal(seen, c("ETproject_Max_12Months.tif", "01_ETproject_January.tif",
                       "12_ETproject_December.tif"))

  pts <- data.frame(id = 1:5,
                    latitude = c(-0.5, -4.5, -5.5, -8.5, 20),
                    longitude = c(-49.5, -45.5, -45.5, -41.5, -45))
  out <- inmet_et0_at(pts, dest_dir = dir, rings = 2, quiet = TRUE)
  expect_equal(out$et0_mm_day[[1]], 1)                         # cell (1, 1)
  centre <- terra::cellFromRowCol(g, 5, 5)
  expect_true(is.na(g[centre][[1]]))
  expect_false(is.na(out$et0_mm_day[[2]]))                     # neighbours' mean
  expect_equal(out$et0_mm_day[[2]],
               mean(g[terra::cellFromRowCol(g, rep(4:6, 3), rep(4:6, each = 3))][[1]],
                    na.rm = TRUE))
  expect_true(is.na(out$et0_mm_day[[5]]))                      # outside the map
  # rings = 1 cannot reach past a 4 x 4 masked block
  one <- inmet_et0_at(pts, dest_dir = dir, rings = 1, quiet = TRUE)
  expect_true(is.na(one$et0_mm_day[[4]]))
  three <- inmet_et0_at(pts, dest_dir = dir, rings = 3, quiet = TRUE)
  expect_false(is.na(three$et0_mm_day[[4]]))
  expect_named(out, c("id", "latitude", "longitude", "et0_mm_day"))
  easy <- inmet_et0_at(pts[1, ], dest_dir = dir, rings = 3, quiet = TRUE)
  expect_equal(easy$et0_mm_day, 1)                 # no search needed
})

test_that("the evapotranspiration maps validate input and report failures", {
  skip_if_not_installed("terra")
  dir <- withr::local_tempdir()
  expect_error(inmet_et0_grid("july", dest_dir = dir), "must be one of")
  expect_error(inmet_et0_grid(c("jan", "feb"), dest_dir = dir), "must be one of")
  expect_error(inmet_et0_grid(refresh = NA), "refresh")
  expect_error(inmet_et0_at(1), "latitude")
  expect_error(inmet_et0_at(data.frame(latitude = 0, longitude = 0), rings = 0), "rings")
  local_mocked_bindings(.fetch_file = function(...) FALSE)
  expect_error(inmet_et0_grid(dest_dir = dir, quiet = TRUE), "could not be downloaded")
  local_mocked_bindings(requireNamespace = function(...) FALSE, .package = "base")
  expect_error(inmet_et0_grid(dest_dir = dir), "terra")
})
