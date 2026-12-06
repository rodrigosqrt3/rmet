#' Interpolate station values to other locations
#'
#' Estimates a variable at any location (for example, the centroids of
#' municipalities or the points of a grid) from the values observed at the
#' stations, by inverse-distance weighting or ordinary kriging of the nearest stations.
#'
#' @param x A data frame with one row per station: `latitude`, `longitude`
#'   and the column named in `variable`, such as monthly or daily values of a
#'   single period. Stations with a missing value are ignored.
#' @param targets A data frame with `latitude` and `longitude` columns.
#' @param variable Name of the numeric column of `x` to interpolate.
#' @param method `"idw"` (inverse-distance weighting, the default) or
#'   `"kriging"` (ordinary kriging with a variogram fitted to the stations).
#' @param model Variogram model for kriging: `"spherical"` or `"exponential"`.
#' @param power Exponent of the distance in the weights (2 by default; IDW
#'   only).
#' @param k Number of nearest stations used for each target.
#' @param max_distance_km Stations farther than this from a target are not
#'   used; targets without any station in range get `NA`.
#'
#' @return `targets` with the interpolated column (named as `variable`),
#'   `n_stations` (stations used) and `nearest_km` (distance to the closest
#'   one). With kriging there is also `se`, the kriging standard error, and the
#'   fitted variogram (`model`, `nugget`, `psill`, `range_km`) is kept in the
#'   `variogram` attribute.
#'
#' @details
#' Kriging fits the semivariogram once, to all stations, as a nugget plus a
#' spherical or exponential component (range searched on a grid, nugget and
#' partial sill by weighted least squares on binned semivariances, distances
#' in km), then solves the ordinary-kriging system on the `k` nearest stations
#' of each target. Unlike IDW it can say how uncertain the estimate is (`se`),
#' and the weights account for clustering of stations. At least five stations
#' with distinct coordinates are required.
#'
#' A target that coincides with a station gets that station's value. Inverse
#' distance weighting is simple and makes no assumption about the spatial
#' structure, but it cannot extrapolate beyond the observed values, ignores
#' elevation, and is poor for rainfall in sparse networks; use it for a first
#' estimate or for filling gaps, not for precise surfaces.
#'
#' @examples
#' stations <- inmet_stations(state = "RS", source = "bundled")
#' stations$elevation_obs <- stations$elevation
#' targets <- data.frame(latitude = c(-30, -29), longitude = c(-51, -53))
#' inmet_interpolate(stations, targets, "elevation_obs", k = 3)
#' @seealso [inmet_nearest()], [inmet_monthly()]
#' @export
inmet_interpolate <- function(x, targets, variable, method = c("idw", "kriging"),
                              model = c("spherical", "exponential"),
                              power = 2, k = 5L, max_distance_km = Inf) {
  method <- match.arg(method)
  model <- match.arg(model)
  if (!is.data.frame(x) || !all(c("latitude", "longitude") %in% names(x))) {
    stop("`x` must be a data frame with `latitude` and `longitude` columns.",
         call. = FALSE)
  }
  if (!is.data.frame(targets) || !all(c("latitude", "longitude") %in% names(targets))) {
    stop("`targets` must be a data frame with `latitude` and `longitude` columns.",
         call. = FALSE)
  }
  if (!is.character(variable) || length(variable) != 1L || !is.numeric(x[[variable]])) {
    stop("`variable` must name one numeric column of `x`.", call. = FALSE)
  }
  power <- .validate_number(power, "power", 0.1, 20)
  k <- .validate_positive_integer(k, "k")
  if (!is.numeric(max_distance_km) || length(max_distance_km) != 1L ||
      is.na(max_distance_km) || max_distance_km < 0) {
    stop("`max_distance_km` must be one non-negative number (or Inf).", call. = FALSE)
  }
  target_lat <- .validate_coordinates(targets$latitude, "latitude", 90)
  target_lon <- .validate_coordinates(targets$longitude, "longitude", 180)

  usable <- !is.na(x[[variable]]) & !is.na(x$latitude) & !is.na(x$longitude)
  lat <- as.numeric(x$latitude[usable])
  lon <- as.numeric(x$longitude[usable])
  value <- as.numeric(x[[variable]][usable])

  kriging <- method == "kriging"
  if (kriging) {
    keep <- !duplicated(cbind(lat, lon))
    lat <- lat[keep]; lon <- lon[keep]; value <- value[keep]
    if (length(value) < 5L) {
      stop("Kriging needs at least five stations with distinct coordinates.",
           call. = FALSE)
    }
    vg <- .fit_variogram(lat, lon, value, model)
  }

  estimate <- numeric(length(target_lat))
  se <- rep(NA_real_, length(target_lat))
  used <- integer(length(target_lat))
  nearest <- numeric(length(target_lat))
  for (i in seq_along(target_lat)) {
    distance <- .haversine_km(target_lat[[i]], target_lon[[i]], lat, lon)
    picked <- order(distance)[seq_len(min(k, length(distance)))]
    picked <- picked[distance[picked] <= max_distance_km]
    used[[i]] <- length(picked)
    if (!length(picked)) {
      estimate[[i]] <- NA_real_
      nearest[[i]] <- if (length(distance)) min(distance) else NA_real_
      next
    }
    d <- distance[picked]
    nearest[[i]] <- d[[1]]
    if (kriging) {
      fit <- .krige_point(lat[picked], lon[picked], value[picked], d, vg)
      estimate[[i]] <- fit[[1]]
      se[[i]] <- fit[[2]]
    } else {
      estimate[[i]] <- if (d[[1]] < 1e-6) {
        value[picked[[1]]]
      } else {
        weight <- 1 / d^power
        sum(weight * value[picked]) / sum(weight)
      }
    }
  }
  out <- targets
  out[[variable]] <- estimate
  out$n_stations <- used
  out$nearest_km <- nearest
  if (kriging) {
    out$se <- se
    attr(out, "variogram") <- vg
  }
  out
}

# Variogram value at distance h (km); zero at h = 0 whatever the nugget.
.variogram_value <- function(h, vg) {
  r <- h / vg$range_km
  shape <- if (vg$model == "spherical") {
    ifelse(r >= 1, 1, 1.5 * r - 0.5 * r^3)
  } else {
    1 - exp(-3 * r)
  }
  ifelse(h > 0, vg$nugget + vg$psill * shape, 0)
}

# Distances (km) between all pairs of points.
.pair_km <- function(lat, lon) {
  out <- matrix(0, length(lat), length(lat))
  for (i in seq_along(lat)) out[i, ] <- .haversine_km(lat[[i]], lon[[i]], lat, lon)
  out
}

# Nugget, partial sill and range of a spherical or exponential variogram:
# the range is searched on a grid and, for each range, nugget and partial sill
# come from weighted least squares on the binned semivariances (weights = pairs
# per bin), with both kept non-negative.
.fit_variogram <- function(lat, lon, value, model) {
  dist <- .pair_km(lat, lon)
  upper <- row(dist) < col(dist)
  h <- dist[upper]
  gamma <- 0.5 * (value[row(dist)[upper]] - value[col(dist)[upper]])^2
  cutoff <- max(h) / 2
  keep <- h <= cutoff
  bin <- pmin(ceiling(h[keep] / cutoff * 15), 15)
  n <- tabulate(bin, 15)
  occupied <- n > 0
  hb <- as.numeric(tapply(h[keep], factor(bin, 1:15), mean))[occupied]
  gb <- as.numeric(tapply(gamma[keep], factor(bin, 1:15), mean))[occupied]
  n <- n[occupied]
  best <- NULL
  for (range in seq(cutoff * 0.1, max(h), length.out = 40)) {
    shape <- .variogram_value(hb, list(model = model, nugget = 0, psill = 1,
                                       range_km = range))
    design <- cbind(1, shape)
    coef <- stats::lm.wfit(design, gb, n)$coefficients
    if (anyNA(coef) || coef[[2]] <= 0) coef <- c(mean(gb), 0)
    if (coef[[1]] < 0) {
      coef <- c(0, sum(n * shape * gb) / sum(n * shape^2))
    }
    sse <- sum(n * (gb - coef[[1]] - coef[[2]] * shape)^2)
    if (is.null(best) || sse < best$sse) {
      best <- list(model = model, nugget = coef[[1]], psill = coef[[2]],
                   range_km = range, sse = sse)
    }
  }
  best$sse <- NULL
  best
}

# Ordinary kriging at one target from its neighbours: estimate and standard
# error. `d` are the distances from the target to the neighbours.
.krige_point <- function(lat, lon, value, d, vg) {
  m <- length(value)
  system <- matrix(1, m + 1L, m + 1L)
  system[m + 1L, m + 1L] <- 0
  system[seq_len(m), seq_len(m)] <- .variogram_value(.pair_km(lat, lon), vg)
  rhs <- c(.variogram_value(d, vg), 1)
  # A singular system (no spatial variation at all, e.g. constant values):
  # the best estimate is the neighbours' mean, with no error estimate.
  solution <- tryCatch(solve(system, rhs), error = function(e) NULL)
  if (is.null(solution)) return(c(mean(value), NA_real_))
  weights <- solution[seq_len(m)]
  variance <- sum(solution * rhs)
  c(sum(weights * value), sqrt(max(variance, 0)))
}
