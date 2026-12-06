# Cache of parsed station files.
#
# Reading a station file from the ZIP archive means decompressing and parsing
# it, which takes most of the time of inmet_read() (about 17 s for a full year
# of 4 million rows). The parsed result of every station file is therefore
# saved the first time it is read, in `<dest_dir>/<year>.parsed/`, and loaded
# from there later (about 3 s for the whole year, 0.02 s for one station).
#
# * The cache is filled lazily: only the files that are read are stored.
# * `signature` records the size and modification time of the ZIP; if the
#   archive changes (a newer version was downloaded) the cache is discarded.
# * `.parse_version` is bumped whenever the parser or the columns change.
# * Files are written to a temporary name and renamed, and unreadable cache
#   files are ignored, so a damaged cache never breaks reading: the original
#   archive is always the source of truth.

.parse_version <- 2L

.parsed_cache_dir <- function(dest_dir, year) {
  file.path(dest_dir, paste0(year, ".parsed"))
}

.archive_signature <- function(archive) {
  info <- file.info(archive)
  paste(.parse_version, format(info$size, scientific = FALSE),
        format(as.numeric(info$mtime), scientific = FALSE, digits = 15))
}

# A handle for one archive: the directory and whether it is usable. The
# directory is created and validated here (and emptied when it belongs to a
# different version of the archive). Returns NULL if the cache is disabled or
# cannot be written.
.parsed_cache_open <- function(archive, enabled = TRUE) {
  if (!enabled) return(NULL)
  dest_dir <- dirname(archive)
  year <- sub("\\.zip$", "", basename(archive))
  dir <- .parsed_cache_dir(dest_dir, year)
  signature <- .archive_signature(archive)
  marker <- file.path(dir, "signature")
  current <- if (file.exists(marker)) tryCatch(readLines(marker, n = 1L, warn = FALSE),
                                               error = function(e) "") else NULL
  if (!identical(current, signature)) {
    if (dir.exists(dir)) unlink(dir, recursive = TRUE, force = TRUE)
    ok <- tryCatch({
      dir.create(dir, recursive = TRUE, showWarnings = FALSE) &&
        { writeLines(signature, marker); TRUE }
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (!isTRUE(ok)) return(NULL)
  }
  list(dir = dir)
}

.parsed_cache_file <- function(cache, entry_index) {
  file.path(cache$dir, sprintf("e%05d.rds", entry_index))
}

# Parsed data of the entry (NULL for "no data rows"), or `NA` when it is not
# cached (or the cached file cannot be read).
.parsed_cache_get <- function(cache, entry_index) {
  if (is.null(cache)) return(NA)
  path <- .parsed_cache_file(cache, entry_index)
  if (!file.exists(path)) return(NA)
  stored <- tryCatch(readRDS(path), error = function(e) NULL)
  if (!is.list(stored) || is.null(stored$version) || stored$version != .parse_version) return(NA)
  if (isTRUE(stored$empty)) return(NULL)
  n <- stored$n
  ids <- stored$ids
  columns <- c(
    lapply(ids, function(value) rep(value, n)),
    list(datetime = .POSIXct(stored$datetime, tz = "UTC")),
    stored$measures
  )
  .new_data_frame(columns, n)
}

.parsed_cache_put <- function(cache, entry_index, data) {
  if (is.null(cache)) return(invisible(FALSE))
  id_names <- setdiff(.inmet_id_columns(), "datetime")
  stored <- if (is.null(data)) {
    list(version = .parse_version, empty = TRUE)
  } else {
    unclassed <- unclass(data)
    list(
      version = .parse_version, empty = FALSE, n = nrow(data),
      ids = lapply(unclassed[id_names], function(v) v[[1]]),
      datetime = as.numeric(unclassed$datetime),
      measures = unclassed[setdiff(names(unclassed), .inmet_id_columns())]
    )
  }
  path <- .parsed_cache_file(cache, entry_index)
  temporary <- paste0(path, ".tmp")
  ok <- tryCatch({
    connection <- gzfile(temporary, "wb", compression = 1L)
    tryCatch(saveRDS(stored, connection), finally = close(connection))
    file.rename(temporary, path)
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!isTRUE(ok)) unlink(temporary, force = TRUE)
  invisible(isTRUE(ok))
}
