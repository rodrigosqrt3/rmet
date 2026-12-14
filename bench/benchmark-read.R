# Reproducible timings of reading a full INMET year with rmet.
#
#   Rscript bench/benchmark-read.R 2023 [path/to/cache]
#
# Downloads the archive if it is not in the cache (about 100 MB). Reports, for
# the same year: reading from the archive without the parsed cache, building
# the parsed cache, reading it back (full year, one station, two variables),
# and checks that every path gives the identical data frame.
#
# Reference (Windows 11, R 4.6.2, one core, year 2023, 4.2 million rows,
# 553 stations; rmet 0.4.0.9000):
#
#   archive, no parsed cache        ~14 s
#   archive, building the cache     ~22 s   (once)
#   parsed cache, full year         ~4-6 s
#   parsed cache, one station       ~0.1 s
#   parsed cache, 3 stations        ~0.1 s

args <- commandArgs(trailingOnly = TRUE)
year <- if (length(args) >= 1L) as.integer(args[[1]]) else 2023L
cache <- if (length(args) >= 2L) args[[2]] else rmet::inmet_cache_dir()

if (requireNamespace("pkgload", quietly = TRUE) && file.exists("DESCRIPTION")) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  library(rmet)
}

inmet_download(year, dest_dir = cache, quiet = TRUE)
unlink(file.path(cache, paste0(year, ".parsed")), recursive = TRUE)

timed <- function(label, expr) {
  elapsed <- system.time(value <- expr)[["elapsed"]]
  cat(sprintf("%-34s %7.2f s\n", label, elapsed))
  value
}

plain <- timed("archive, no parsed cache", inmet_read(year, dest_dir = cache, quiet = TRUE, parsed_cache = FALSE))
built <- timed("archive, building parsed cache", inmet_read(year, dest_dir = cache, quiet = TRUE))
warm <- timed("parsed cache, full year", inmet_read(year, dest_dir = cache, quiet = TRUE))
one <- timed("parsed cache, one station", inmet_read(year, stations = "A801", dest_dir = cache, quiet = TRUE))
few <- timed("parsed cache, 3 stations, 2 vars",
             inmet_read(year, stations = c("A801", "A802", "A803"),
                        variables = c("temp_dry_c", "precip_mm"), dest_dir = cache, quiet = TRUE))

cat("\nrows:", format(nrow(plain), big.mark = ","), " stations:", length(unique(plain$station_code)), "\n")
cat("identical results (archive / built / cache):", identical(plain, built) && identical(plain, warm), "\n")
cat("cache size on disk:", round(sum(file.size(list.files(file.path(cache, paste0(year, ".parsed")), full.names = TRUE))) / 1e6),
    "MB; archive:", round(file.size(file.path(cache, paste0(year, ".zip"))) / 1e6), "MB\n")
