# Validation on long real series. Needs the INMET archives of the years in
# `cache` (about 2.5 GB for 2000-2025; download them with inmet_download()).
#
#   1. Rebuild the margEVT data set `sp_mirante` (station A701) from the raw
#      archives with rmet and compare it with the published data set.
#   2. Porto Alegre (A801), 2000-2024: annual maxima for 1 to 24 h, GEV fits,
#      return levels, IDF curves and peaks over a threshold; the GEV fit is
#      compared with evd::fgev on the same maxima.
#
#   Rscript bench/validation-long-series.R <cache-dir>

args <- commandArgs(TRUE)
cache <- if (length(args)) args[[1]] else "cache"
suppressMessages(pkgload::load_all(".", quiet = TRUE))
tm <- function(e) unname(system.time(e)[["elapsed"]])
have <- as.integer(sub("\\.zip$", "", list.files(cache, "^[0-9]{4}\\.zip$")))
cat("archives:", paste(range(have), collapse = "-"), "(", length(have), "years )\n")
missing <- setdiff(2006:2025, have)
if (length(missing)) stop("Missing archives for: ", paste(missing, collapse = ", "))

# ---- 1. sp_mirante --------------------------------------------------------
if (requireNamespace("margEVT", quietly = TRUE)) {
  cat("\n== 1. Rebuilding margEVT::sp_mirante (A701) ==\n")
  years <- 2006:2025
  t_read <- tm(h <- inmet_read(years, stations = "A701", dest_dir = cache, quiet = TRUE))
  h <- inmet_qc(h, action = "remove", quiet = TRUE)
  d <- inmet_daily(h, min_hours = 20L)
  d <- d[d$station_code == "A701", ]
  d <- d[order(d$date), ]
  cat(sprintf("read %d hourly rows of %d years in %.1f s; %d daily rows\n", nrow(h), length(years), t_read, nrow(d)))
  ref <- margEVT::sp_mirante
  ref <- ref[ref$date <= max(d$date), ]
  j <- merge(ref, d, by = "date", suffixes = c(".ref", ".rmet"))
  cat(sprintf("days in common: %d of %d in sp_mirante (up to %s)\n", nrow(j), nrow(ref), max(d$date)))
  for (v in c("precip_mm", "temp_max_c", "temp_mean_c", "humid_rel_mean_pct", "pressure_station_mean_hpa", "wind_gust_max_ms")) {
    a <- j[[paste0(v, ".ref")]]; b <- j[[paste0(v, ".rmet")]]
    both <- !is.na(a) & !is.na(b)
    cat(sprintf("%-28s pairs %5d | max|diff| %-8.3g | NA mismatch %d\n", v, sum(both),
                if (any(both)) max(abs(a[both] - b[both])) else NA, sum(xor(is.na(a), is.na(b)))))
  }
  evt <- inmet_evt_data(d, "precip_mm", complete = 0.9)
  cat(sprintf("inmet_evt_data: %d years (%d-%d), %d rows\n", length(unique(evt$year)),
              min(evt$year), max(evt$year), nrow(evt)))
}

# ---- 2. Porto Alegre ------------------------------------------------------
cat("\n== 2. Porto Alegre (A801) ==\n")
years <- 2000:2024
t_read <- tm(h <- inmet_read(years, stations = "A801", dest_dir = cache, quiet = TRUE))
cat(sprintf("%d hourly rows (%d-%d) in %.1f s\n", nrow(h), min(years), max(years), t_read))
comp <- inmet_completeness(h)
print(utils::head(comp, 3))

durations <- c(1, 3, 6, 12, 24)
mx <- lapply(durations, function(k) inmet_annual_maxima(h, "precip_mm", duration = k, min_valid = 0.8, tz = "America/Sao_Paulo"))
names(mx) <- durations
cat("annual maxima (mm) of the last complete years, by duration:\n")
tab <- sapply(mx, function(m) round(m$value[order(m$block)], 1)[seq_len(min(5, nrow(m)))])
cat("blocks per duration:", paste(sapply(mx, nrow), collapse = ", "), "\n")

levels <- do.call(rbind, lapply(names(mx), function(k) {
  fit <- inmet_gev_fit(mx[[k]]$value, "gml")
  rl <- inmet_return_level(fit, c(2, 10, 50, 100), ci = "delta")
  data.frame(hours = as.numeric(k), n = fit$n, shape = round(fit$par[["shape"]], 3), rl[, c("return_period", "level")])
}))
wide <- reshape(levels, idvar = c("hours", "n", "shape"), timevar = "return_period", direction = "wide")
names(wide) <- sub("level\\.", "T", names(wide))
cat("\nGML return levels (mm):\n"); print(wide, row.names = FALSE)

if (requireNamespace("evd", quietly = TRUE)) {
  v <- mx[["24"]]$value
  a <- inmet_gev_fit(v, "ml"); b <- evd::fgev(v)
  cat(sprintf("\n24 h maxima, ML on real data vs evd::fgev: max|diff| = %.2g\n", max(abs(a$par - b$estimate))))
}

idf <- inmet_idf(h, durations = durations, return_period = c(2, 10, 50, 100), min_blocks = 15L, tz = "America/Sao_Paulo")
cat("\nIDF intensity (mm/h):\n")
print(reshape(idf[, c("duration_h", "return_period", "intensity_mm_h")], idvar = "duration_h",
              timevar = "return_period", direction = "wide"), row.names = FALSE, digits = 3)
cat("IDF decreasing with duration at each T:", all(tapply(idf$intensity_mm_h, idf$return_period, function(z) all(diff(z) <= 1e-9))), "\n")
cat("IDF increasing with T at each duration:", all(tapply(idf$intensity_mm_h, idf$duration_h, function(z) all(diff(z) >= -1e-9))), "\n")

d <- inmet_daily(h, min_hours = 20L)
peaks <- inmet_pot(d, "precip_mm", probability = 0.95)
pot <- inmet_pot_return_levels(peaks, return_period = c(10, 50, 100))
am <- inmet_return_levels(inmet_annual_maxima(d, "precip_mm"), return_period = c(10, 50, 100), method = "ml")
cat("\nDaily rainfall: peaks over threshold vs annual maxima (mm)\n")
print(data.frame(T = c(10, 50, 100), POT = round(pot$level, 1), POT_lower = round(pot$lower, 1), POT_upper = round(pot$upper, 1),
                 GEV = round(am$level, 1), GEV_lower = round(am$lower, 1), GEV_upper = round(am$upper, 1)), row.names = FALSE)
