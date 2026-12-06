# Reference products published next to the station data: the official INMET
# climatological normals (spreadsheets) and the design reference
# evapotranspiration maps (GeoTIFF, Zenodo). Both are downloaded on demand into
# the cache directory; nothing is bundled with the package.

.normals_codes <- c(precip = "PREC", temp_mean = "TMEDSECA", humid_rel = "UR",
                    wind_speed = "VENTIN", evaporation = "EVAPOTM")

.normals_url <- function(code) {
  paste0("https://portal.inmet.gov.br/uploads/normais/Normal-Climatologica-",
         code, ".xlsx")
}

.et0_grid_months <- c("jan", "feb", "mar", "apr", "may", "jun",
                      "jul", "aug", "sep", "oct", "nov", "dec")

.et0_grid_url <- function(file) {
  paste0("https://zenodo.org/records/3946836/files/", file, "?download=1")
}

.et0_grid_file <- function(product) {
  if (product == "max_12_months") return("ETproject_Max_12Months.tif")
  i <- match(product, .et0_grid_months)
  sprintf("%02d_ETproject_%s.tif", i, month.name[[i]])
}

# Download `url` to `destfile` through a temporary file, keeping it only when
# `valid(path)` accepts it. Returns TRUE or FALSE; never leaves partial files.
.fetch_file <- function(url, destfile, valid = function(path) TRUE,
                        referer = NULL, timeout = 600L) {
  part <- paste0(destfile, ".part")
  handle <- curl::new_handle()
  curl::handle_setopt(handle, useragent = .rmet_user_agent(),
                      connecttimeout = 60L, timeout = timeout,
                      followlocation = TRUE, failonerror = TRUE)
  if (!is.null(referer)) curl::handle_setopt(handle, referer = referer)
  done <- tryCatch({
    curl::curl_fetch_disk(url, part, handle = handle)
    TRUE
  }, error = function(e) FALSE)
  ok <- done && isTRUE(valid(part)) && file.rename(part, destfile)
  if (!ok && file.exists(part)) file.remove(part)
  ok
}

.reference_dir <- function(dest_dir, name) {
  path <- file.path(dest_dir, name)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  path
}

.need_package <- function(pkg, what) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Package `", pkg, "` is needed to ", what, ". Install it with ",
         "install.packages(\"", pkg, "\").", call. = FALSE)
  }
}

#' Official INMET climatological normals (1991-2020)
#'
#' Downloads, caches and reads the climatological normals that INMET publishes
#' for 1991-2020: monthly and annual long-term means for each station with
#' enough data. They are the *official* values, calculated by INMET with its
#' own completeness rules; [inmet_normals()] computes normals from the hourly
#' data you load, which also works for any period and any station.
#'
#' @param variable One of `"precip"` (total rainfall), `"temp_mean"` (mean air
#'   temperature), `"humid_rel"` (relative humidity), `"wind_speed"` (wind
#'   speed) or `"evaporation"` (the INMET evaporation table).
#' @param dest_dir Cache directory (see [inmet_cache_dir()]); the spreadsheet is
#'   kept in its `normals` sub-folder.
#' @param refresh Download again even if the file is already cached.
#' @param quiet Suppress messages.
#'
#' @return A data frame with `station_code`, `station_name`, `state`, the
#'   twelve monthly values `m01` to `m12` and `annual`, one row per station
#'   (the period is in the `period` attribute). Units are those of INMET's
#'   table for the variable.
#'
#' @details
#' Needs the readxl package. The sheet layout is read from the header row
#' (the one with the month names), so a changed title block does not matter,
#' but a table that no longer has station, name, state, twelve months and the
#' year in that order stops with an error instead of returning wrong columns.
#' INMET relaxes its "complete months" rule for some seasons; see the notes in
#' the spreadsheet itself.
#'
#' @examples
#' \dontrun{
#' rain <- inmet_official_normals("precip")
#' rain[rain$station_code == "A801", ]
#' }
#' @seealso [inmet_normals()] to compute normals from the data,
#'   [inmet_et0_grid()]
#' @export
inmet_official_normals <- function(
    variable = c("precip", "temp_mean", "humid_rel", "wind_speed", "evaporation"),
    dest_dir = inmet_cache_dir(), refresh = FALSE, quiet = FALSE) {
  variable <- match.arg(variable)
  refresh <- .validate_flag(refresh, "refresh")
  quiet <- .validate_flag(quiet, "quiet")
  .need_package("readxl", "read the official normals")
  code <- .normals_codes[[variable]]
  path <- file.path(.reference_dir(dest_dir, "normals"),
                    paste0("Normal-Climatologica-", code, ".xlsx"))
  if (refresh || !file.exists(path)) {
    if (!quiet) message("Downloading the 1991-2020 normals (", variable, ")...")
    ok <- .fetch_file(.normals_url(code), path,
                      valid = function(p) .is_valid_zip(p),
                      referer = "https://portal.inmet.gov.br/normais")
    if (!ok) {
      stop("The normals could not be downloaded from INMET. Check the ",
           "connection and try again.", call. = FALSE)
    }
  }
  .parse_normals(path)
}

.parse_normals <- function(path) {
  raw <- suppressMessages(readxl::read_excel(path, col_names = FALSE,
                                             col_types = "text"))
  fold <- function(x) {
    tolower(iconv(x, to = "ASCII//TRANSLIT", sub = ""))
  }
  head_rows <- seq_len(min(15L, nrow(raw)))
  is_header <- vapply(head_rows, function(i) {
    any(fold(unlist(raw[i, ], use.names = FALSE)) %in% "janeiro", na.rm = TRUE)
  }, logical(1))
  if (!any(is_header) || ncol(raw) < 16L) {
    stop("The normals spreadsheet does not have the expected layout ",
         "(station, name, state, twelve months, year).", call. = FALSE)
  }
  first <- which(is_header)[[1]]
  body <- raw[-seq_len(first), seq_len(16L), drop = FALSE]
  body <- body[!is.na(body[[1]]) & nzchar(trimws(body[[1]])), , drop = FALSE]
  number <- function(x) suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
  out <- data.frame(station_code = trimws(body[[1]]),
                    station_name = trimws(body[[2]]),
                    state = trimws(body[[3]]), stringsAsFactors = FALSE)
  for (i in 1:12) out[[sprintf("m%02d", i)]] <- number(body[[3L + i]])
  out$annual <- number(body[[16]])
  rownames(out) <- NULL
  attr(out, "period") <- "1991-2020"
  out
}

#' Maps of design reference evapotranspiration for Brazil
#'
#' Downloads and caches the gridded maps of the *maximum* reference
#' evapotranspiration (mm per day) used for irrigation project design in
#' Brazil, published on Zenodo by Dias et al. (2020), and returns them as a
#' raster, or extracts their values at points with [inmet_et0_at()].
#'
#' @param product `"max_12_months"` (the maximum over the year, default) or a
#'   month, `"jan"` to `"dec"`, for the maximum of that month.
#' @param dest_dir Cache directory (see [inmet_cache_dir()]); each map, about
#'   42 MB, is kept in its `grids` sub-folder.
#' @param refresh Download again even if the file is already cached.
#' @param quiet Suppress messages.
#' @param x A data frame with `latitude` and `longitude` columns.
#' @param rings How many cells around a point are searched for a value when the
#'   cell itself is empty (water bodies are masked in the maps).
#'
#' @return `inmet_et0_grid()` returns a `SpatRaster` (terra), about 1 km
#'   resolution, WGS 84. `inmet_et0_at()` returns `x` with the column
#'   `et0_mm_day`: the value of the cell containing each point or, when it is
#'   empty, the mean of the non-empty cells within `rings` cells, and `NA`
#'   outside the map.
#'
#' @details
#' Needs the terra package. The files are downloaded once (the data are
#' licensed CC-BY-4.0) and read from the cache afterwards. Compare with
#' [inmet_design_et0()], which derives a design value from a station's own
#' record.
#'
#' @references
#' Dias, S. H. B., Filgueiras, R., Cunha, F. F., Althoff, D. and
#' Fernandes-Filho, E. I. (2020). Maps of reference evapotranspiration for the
#' irrigation project in Brazil. Zenodo. \doi{10.5281/zenodo.3946836}
#'
#' @examples
#' \dontrun{
#' pts <- data.frame(latitude = c(-30.05, -15.8), longitude = c(-51.17, -47.9))
#' inmet_et0_at(pts)
#' inmet_et0_at(pts, product = "jan")
#' }
#' @seealso [inmet_design_et0()], [inmet_official_normals()]
#' @export
inmet_et0_grid <- function(product = "max_12_months", dest_dir = inmet_cache_dir(),
                           refresh = FALSE, quiet = FALSE) {
  product <- .validate_et0_product(product)
  refresh <- .validate_flag(refresh, "refresh")
  quiet <- .validate_flag(quiet, "quiet")
  .need_package("terra", "read the evapotranspiration maps")
  file <- .et0_grid_file(product)
  path <- file.path(.reference_dir(dest_dir, "grids"), file)
  if (refresh || !file.exists(path)) {
    if (!quiet) message("Downloading ", file, " (about 42 MB)...")
    ok <- .fetch_file(.et0_grid_url(file), path,
                      valid = function(p) file.size(p) > 0,
                      timeout = 3600L)
    if (!ok) {
      stop("The map could not be downloaded from Zenodo. Check the ",
           "connection and try again.", call. = FALSE)
    }
  }
  terra::rast(path)
}

.validate_et0_product <- function(product) {
  valid <- c("max_12_months", .et0_grid_months)
  if (!is.character(product) || length(product) != 1L || !product %in% valid) {
    stop("`product` must be one of: ", paste(valid, collapse = ", "), ".",
         call. = FALSE)
  }
  product
}

#' @rdname inmet_et0_grid
#' @export
inmet_et0_at <- function(x, product = "max_12_months", dest_dir = inmet_cache_dir(),
                         rings = 2L, refresh = FALSE, quiet = FALSE) {
  if (!is.data.frame(x) || !all(c("latitude", "longitude") %in% names(x))) {
    stop("`x` must be a data frame with `latitude` and `longitude` columns.",
         call. = FALSE)
  }
  rings <- .validate_positive_integer(rings, "rings")
  lat <- .validate_coordinates(x$latitude, "latitude", 90)
  lon <- .validate_coordinates(x$longitude, "longitude", 180)
  grid <- inmet_et0_grid(product, dest_dir, refresh = refresh, quiet = quiet)
  x$et0_mm_day <- .raster_neighbourhood(grid, lon, lat, rings)
  x
}

# Value of the cell under each point; where it is empty, the mean of the
# non-empty cells in square windows of growing size, up to `rings` cells.
.raster_neighbourhood <- function(grid, lon, lat, rings) {
  cell <- terra::cellFromXY(grid, cbind(lon, lat))
  at <- terra::rowColFromCell(grid, cell)
  out <- rep(NA_real_, length(cell))
  inside <- !is.na(cell)
  out[inside] <- grid[cell[inside]][[1]]
  for (ring in seq_len(rings)) {
    todo <- which(is.na(out) & !is.na(cell))
    if (!length(todo)) break
    offsets <- as.matrix(expand.grid(dr = -ring:ring, dc = -ring:ring))
    for (j in todo) {
      cells <- terra::cellFromRowCol(grid, at[j, 1] + offsets[, 1],
                                     at[j, 2] + offsets[, 2])
      cells <- cells[!is.na(cells)]
      v <- grid[cells][[1]]
      if (any(!is.na(v))) out[[j]] <- mean(v, na.rm = TRUE)
    }
  }
  out
}
