# Parquet export and import. A year is stored as one file,
# <path>/year=<year>/part-0.parquet (Hive-style folders, so that arrow,
# DuckDB, Spark, pandas or polars can open the whole folder as one dataset),
# sorted by station and time. Writing needs the 'nanoparquet' package.

.has_package <- function(package) requireNamespace(package, quietly = TRUE)

.require_nanoparquet <- function() {
  if (!.has_package("nanoparquet")) {
    stop("Package 'nanoparquet' is needed for Parquet files. ",
         "Install it with install.packages(\"nanoparquet\").", call. = FALSE)
  }
}

.parquet_file <- function(path, year) {
  file.path(path, paste0("year=", year), "part-0.parquet")
}

# The signature of the archive and the options a file was written with, kept
# in the Parquet key-value metadata.
.parquet_meta <- function(file) {
  kv <- nanoparquet::read_parquet_metadata(file)$file_meta_data$key_value_metadata[[1]]
  stats::setNames(kv$value, kv$key)
}

#' Export INMET data to Parquet files
#'
#' Writes each year to one Parquet file, sorted by station and time. Parquet is
#' a compact columnar format that is read in about a second per year, and that
#' R (with `arrow` or `duckdb`), Python, Spark and others can open directly. The
#' files are laid out as `<path>/year=<year>/part-0.parquet`, so the folder
#' `path` can be opened as one partitioned dataset, for example with
#' `arrow::open_dataset(path)` or DuckDB's `read_parquet("path/*/*.parquet",
#' hive_partitioning = TRUE)`.
#'
#' A year that was already exported from the same archive with the same
#' options is skipped, so calling the function again is cheap; the archive of
#' the current year is exported again when it has been updated.
#'
#' @param years Integer vector of years whose archives are in `dest_dir`.
#' @param dest_dir Directory containing `<year>.zip` archives.
#' @param path Directory for the Parquet files. Default: `parquet/` inside
#'   `dest_dir`.
#' @param drop_empty Drop hours in which every measurement is missing, as in
#'   [inmet_read()]. Use `FALSE` for a complete hourly grid.
#' @param compression `"zstd"` (default, smallest files), `"snappy"` (fastest
#'   to write), `"gzip"` or `"uncompressed"`.
#' @param overwrite Write again even when the file is up to date.
#' @param quiet Suppress progress messages.
#'
#' @return Invisibly, a data frame with one row per year: `year`, `file`,
#'   `rows`, `size_mb` and `status` (`"written"` or `"up to date"`).
#'
#' @details Needs the `nanoparquet` package (in Suggests). The columns and
#'   units are those of [inmet_read()]; `datetime` is stored as a UTC
#'   timestamp. Read the files back with [inmet_read_parquet()].
#'
#' @examples
#' \donttest{
#' cache <- file.path(tempdir(), "rmet")
#' inmet_download(2023, dest_dir = cache)
#' inmet_export_parquet(2023, dest_dir = cache)
#' }
#' @seealso [inmet_read_parquet()], [inmet_read()]
#' @export
inmet_export_parquet <- function(years, dest_dir = inmet_cache_dir(),
                                 path = file.path(dest_dir, "parquet"),
                                 drop_empty = TRUE,
                                 compression = c("zstd", "snappy", "gzip", "uncompressed"),
                                 overwrite = FALSE, quiet = FALSE) {
  years <- .validate_years(years)
  dest_dir <- .validate_directory(dest_dir, "dest_dir")
  drop_empty <- .validate_flag(drop_empty, "drop_empty")
  overwrite <- .validate_flag(overwrite, "overwrite")
  quiet <- .validate_flag(quiet, "quiet")
  compression <- match.arg(compression)
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("`path` must be a single directory name.", call. = FALSE)
  }
  .require_nanoparquet()

  report <- lapply(years, function(year) {
    archive <- file.path(dest_dir, paste0(year, ".zip"))
    if (!file.exists(archive)) {
      stop(sprintf("ZIP for year %d not found at '%s'. Run inmet_download(%d) first.",
                   year, archive, year), call. = FALSE)
    }
    target <- .parquet_file(path, year)
    wanted <- c(rmet_signature = .archive_signature(archive),
                rmet_drop_empty = as.character(drop_empty))
    if (!overwrite && file.exists(target)) {
      have <- tryCatch(.parquet_meta(target), error = function(e) character())
      if (identical(unname(have[names(wanted)]), unname(wanted))) {
        if (!quiet) message("Year ", year, " is up to date.")
        return(data.frame(year = year, file = target,
                          rows = nanoparquet::read_parquet_info(target)$num_rows,
                          size_mb = file.size(target) / 1e6, status = "up to date"))
      }
    }
    # an existing parsed cache is used (much faster); none is created
    data <- unclass(inmet_read(year, dest_dir = dest_dir, drop_empty = drop_empty,
                               parsed_cache = dir.exists(.parsed_cache_dir(dest_dir, year)),
                               quiet = TRUE))
    data <- as.data.frame(data, stringsAsFactors = FALSE)
    if (!dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE) &&
        !dir.exists(dirname(target))) {
      stop("Could not create the directory '", dirname(target), "'.", call. = FALSE)
    }
    partial <- paste0(target, ".tmp")
    on.exit(unlink(partial), add = TRUE)
    nanoparquet::write_parquet(data, partial, compression = compression, metadata = wanted)
    file.rename(partial, target)
    if (!quiet) {
      message(sprintf("Year %d: %s rows written to %s (%.0f MB).", year,
                      format(nrow(data), big.mark = ","), target, file.size(target) / 1e6))
    }
    data.frame(year = year, file = target, rows = nrow(data),
               size_mb = file.size(target) / 1e6, status = "written")
  })
  invisible(do.call(rbind, report))
}

#' Read INMET data from Parquet files
#'
#' Reads the files written by [inmet_export_parquet()]. A full year of hourly
#' data (about 4 million rows) loads in around a second, several times faster
#' than [inmet_read()] from a warm cache, and only the requested columns are
#' read from disk.
#'
#' @inheritParams inmet_read
#' @param path Directory with the exported files. Default: `parquet/` inside
#'   [inmet_cache_dir()].
#' @param tz Output time zone, as in [inmet_read()].
#'
#' @return The same kind of data frame as [inmet_read()]: sorted by station
#'   and time, with the class `rmet_hourly`.
#'
#' @examples
#' \donttest{
#' cache <- file.path(tempdir(), "rmet")
#' inmet_download(2023, dest_dir = cache)
#' inmet_export_parquet(2023, dest_dir = cache)
#' poa <- inmet_read_parquet(2023, stations = "A801", path = file.path(cache, "parquet"))
#' }
#' @seealso [inmet_export_parquet()], [inmet_read()]
#' @export
inmet_read_parquet <- function(years, stations = NULL,
                               path = file.path(inmet_cache_dir(), "parquet"),
                               variables = NULL, start_date = NULL, end_date = NULL,
                               tz = "UTC", quiet = FALSE) {
  years <- .validate_years(years)
  quiet <- .validate_flag(quiet, "quiet")
  tz <- .validate_timezone(tz)
  stations <- .validate_character_filter(stations, "stations", uppercase = TRUE)
  variables <- .validate_character_filter(variables, "variables")
  bounds <- .validate_date_bounds(start_date, end_date, tz)
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("`path` must be a single directory name.", call. = FALSE)
  }
  .require_nanoparquet()

  by_year <- lapply(years, function(year) {
    file <- .parquet_file(path, year)
    if (!file.exists(file)) {
      stop(sprintf("No Parquet file for year %d at '%s'. Run inmet_export_parquet(%d) first.",
                   year, file, year), call. = FALSE)
    }
    if (!quiet) message("Reading year ", year, " ...")
    columns <- NULL
    if (!is.null(variables)) {
      available <- nanoparquet::read_parquet_schema(file)$name[-1L]
      keep <- intersect(c(.inmet_id_columns(), variables), available)
      columns <- available[available %in% keep]
    }
    data <- as.data.frame(nanoparquet::read_parquet(file, col_select = columns),
                          stringsAsFactors = FALSE)
    if (!is.null(stations)) data <- data[data$station_code %in% stations, , drop = FALSE]
    if (!is.null(bounds$start)) data <- data[data$datetime >= bounds$start, , drop = FALSE]
    if (!is.null(bounds$end)) data <- data[data$datetime <= bounds$end, , drop = FALSE]
    data
  })

  if (!is.null(stations)) {
    present <- unique(unlist(lapply(by_year, function(d) d$station_code)))
    absent <- setdiff(stations, present)
    if (length(absent)) {
      warning("Station(s) not found: ", paste(absent, collapse = ", "), call. = FALSE)
    }
  }
  if (!is.null(variables)) {
    known <- setdiff(names(by_year[[1L]]), .inmet_id_columns())
    unknown <- setdiff(variables, known)
    if (length(unknown)) {
      warning("Unknown variables ignored: ", paste(unknown, collapse = ", "), call. = FALSE)
    }
  }

  out <- do.call(rbind, by_year)
  rownames(out) <- NULL
  attr(out$datetime, "tzone") <- tz
  .as_rmet(out, "rmet_hourly")
}
