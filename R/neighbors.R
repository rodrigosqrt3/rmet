# Estimates of a station from its neighbours, shared by inmet_fill_neighbors()
# and inmet_qc_spatial().
#
# Every station is regressed, one neighbour at a time, on the hours (or days)
# that both have; the best neighbours (highest R^2, within a distance) predict
# the station at any time, weighted by their R^2.

# Wide matrix (stations x distinct times) of one variable.
.neighbor_matrix <- function(x, variable) {
  if (!is.data.frame(x) || !all(c("station_code", "latitude", "longitude") %in% names(x))) {
    stop("`x` needs the columns `station_code`, `latitude` and `longitude`.", call. = FALSE)
  }
  hourly <- inherits(x[["datetime"]], "POSIXct")
  if (!hourly && !inherits(x[["date"]], "Date")) {
    stop("`x` must have a POSIXct `datetime` or a Date `date` column.", call. = FALSE)
  }
  if (!is.character(variable) || length(variable) != 1L || !variable %in% names(x)) {
    stop("`variable` must be one numeric column of `x`.", call. = FALSE)
  }
  position <- if (hourly) round(as.numeric(x$datetime) / 3600) else as.numeric(x$date)
  stations <- unique(x$station_code)
  times <- sort(unique(position))
  row_station <- match(x$station_code, stations)
  row_time <- match(position, times)
  first <- match(seq_along(stations), row_station)
  values <- as.numeric(x[[variable]])
  flag <- x[[paste0(variable, "_flag")]]
  if (!is.null(flag)) values[!is.na(flag)] <- NA_real_
  w <- matrix(NA_real_, length(stations), length(times))
  w[cbind(row_station, row_time)] <- values
  list(w = w, stations = stations, times = times, hourly = hourly,
       row_station = row_station, row_time = row_time,
       latitude = as.numeric(x$latitude[first]), longitude = as.numeric(x$longitude[first]))
}

# Least squares line of y on x; points with a residual above four robust
# standard deviations (from the MAD) are dropped and the line is fitted again,
# so that a few wrong values do not spoil the fit. NULL if it is degenerate.
.robust_line <- function(x, y) {
  line <- function(x, y) {
    variance <- stats::var(x)
    if (length(x) < 3L || !is.finite(variance) || variance == 0 || stats::var(y) == 0) return(NULL)
    slope <- stats::cov(x, y) / variance
    list(intercept = mean(y) - slope * mean(x), slope = slope, r2 = stats::cor(x, y)^2)
  }
  fit <- line(x, y)
  if (is.null(fit)) return(NULL)
  residual <- y - fit$intercept - fit$slope * x
  scale <- 1.4826 * stats::median(abs(residual - stats::median(residual)))
  if (is.finite(scale) && scale > 0) {
    keep <- abs(residual) <= 4 * scale
    if (!all(keep) && sum(keep) >= 3L) {
      refit <- line(x[keep], y[keep])
      if (!is.null(refit)) {
        fit <- refit
        x <- x[keep]
        y <- y[keep]
      }
    }
  }
  n <- length(x)
  c(intercept = fit$intercept, slope = fit$slope, r2 = fit$r2,
    sigma = sqrt(max((1 - fit$r2) * stats::var(y) * (n - 1) / max(n - 2, 1), 0)), n = n)
}

# For each station, the neighbours and regression of the station on them.
.neighbor_models <- function(m, n_neighbors, max_distance_km, min_overlap, min_r2) {
  w <- m$w
  lapply(seq_along(m$stations), function(i) {
    distance <- .haversine_km(m$latitude[[i]], m$longitude[[i]], m$latitude, m$longitude)
    candidates <- which(!is.na(distance) & distance <= max_distance_km & seq_along(distance) != i)
    candidates <- candidates[order(distance[candidates])]
    found <- list()
    for (j in candidates) {
      both <- which(!is.na(w[i, ]) & !is.na(w[j, ]))
      if (length(both) < min_overlap) next
      fit <- .robust_line(w[j, both], w[i, both])
      if (is.null(fit) || fit[["r2"]] < min_r2) next
      found[[length(found) + 1L]] <- c(neighbor = j, fit, distance = distance[[j]])
    }
    if (!length(found)) return(NULL)
    table <- do.call(rbind, found)
    table <- table[order(-table[, "r2"]), , drop = FALSE]
    table[seq_len(min(n_neighbors, nrow(table))), , drop = FALSE]
  })
}

# Prediction of station i at all times, from its neighbours (NA where none has a
# value), and the standard error of the prediction.
.neighbor_predict <- function(m, model, lower = -Inf, upper = Inf) {
  n_times <- ncol(m$w)
  weight_sum <- numeric(n_times)
  total <- numeric(n_times)
  sigma_total <- numeric(n_times)
  count <- integer(n_times)
  for (k in seq_len(nrow(model))) {
    neighbor <- m$w[model[k, "neighbor"], ]
    ok <- !is.na(neighbor)
    prediction <- model[k, "intercept"] + model[k, "slope"] * neighbor[ok]
    weight_sum[ok] <- weight_sum[ok] + model[k, "r2"]
    total[ok] <- total[ok] + model[k, "r2"] * prediction
    sigma_total[ok] <- sigma_total[ok] + model[k, "r2"] * model[k, "sigma"]
    count[ok] <- count[ok] + 1L
  }
  value <- ifelse(weight_sum > 0, total / weight_sum, NA_real_)
  sigma <- ifelse(weight_sum > 0, sigma_total / weight_sum, NA_real_)
  list(value = pmin(pmax(value, lower), upper), sigma = sigma, n = count)
}

.neighbor_arguments <- function(n_neighbors, max_distance_km, min_overlap, min_r2) {
  list(
    n_neighbors = .validate_positive_integer(n_neighbors, "n_neighbors"),
    max_distance_km = .validate_number(max_distance_km, "max_distance_km", 0, Inf),
    min_overlap = .validate_positive_integer(min_overlap, "min_overlap"),
    min_r2 = .validate_number(min_r2, "min_r2", 0, 1)
  )
}

#' Fill gaps from neighbouring stations
#'
#' Fills missing values of a station with the values estimated from nearby
#' stations: the station is regressed, one neighbour at a time, on the
#' simultaneous values they share, and the best neighbours (highest R^2)
#' predict it where it is missing. Unlike [inmet_fill()], this can fill long
#' gaps, but it needs several stations with overlapping records. Every filled
#' value is marked.
#'
#' @param x Hourly ([inmet_read()]) or daily ([inmet_daily()]) data of
#'   several stations, with `station_code`, `latitude` and `longitude`.
#' @param variables Measurement columns to fill. By default air temperature,
#'   dew point, humidity, pressure and wind speed, where neighbours predict
#'   well. Precipitation and radiation can be named, but are poorly predicted
#'   from other stations (rain is local), so check the R^2 first.
#' @param n_neighbors Maximum number of neighbours used for each station.
#' @param max_distance_km Largest distance to a neighbour.
#' @param min_overlap Minimum number of shared values to fit a regression
#'   (default 100 for hourly and 30 for daily data when `NULL`).
#' @param min_r2 Minimum R^2 of a neighbour (default 0.8).
#' @param add_rows Also create the rows (hours or days) that are missing from a
#'   station's record, between its first and last time, when they can be
#'   filled. Default `FALSE`: only missing values of existing rows are filled.
#'
#' @return `x` with filled values and a `<variable>_filled` column holding
#'   `"neighbor"` for each filled value (existing marks, for example from
#'   [inmet_fill()], are kept). The attribute `neighbor_models` is a data
#'   frame with the neighbours used for each station, their R^2 and the
#'   residual standard error of the regression.
#'
#' @details
#' Estimates are limited to the physical range of each variable (see
#' [inmet_qc()]). Fill short gaps first with [inmet_fill()] if you want to use
#' interpolation where it is more accurate. Prefer values from the QC'd data:
#' flagged values (see [inmet_qc()]) are ignored both when fitting and when
#' predicting.
#'
#' @examples
#' set.seed(1)
#' time <- seq(as.POSIXct("2020-01-01", tz = "UTC"), by = "hour", length.out = 24 * 40)
#' base <- 20 + 6 * sin(2 * pi * as.numeric(time) / 86400)
#' make <- function(code, lat, offset) {
#'   data.frame(station_code = code, latitude = lat, longitude = -51, datetime = time,
#'              temp_dry_c = base + offset + rnorm(length(time), 0, 0.3))
#' }
#' x <- rbind(make("A", -30, 0), make("B", -30.2, 1), make("C", -30.4, -1))
#' x$temp_dry_c[10:40] <- NA
#' filled <- inmet_fill_neighbors(x, "temp_dry_c")
#' table(filled$temp_dry_c_filled, useNA = "ifany")
#' @seealso [inmet_fill()], [inmet_qc_spatial()], [inmet_interpolate()]
#' @export
inmet_fill_neighbors <- function(x, variables = NULL, n_neighbors = 3L,
                                 max_distance_km = 150, min_overlap = NULL,
                                 min_r2 = 0.8, add_rows = FALSE) {
  if (.is_no_data(x)) return(x)
  add_rows <- .validate_flag(add_rows, "add_rows")
  hourly <- is.data.frame(x) && inherits(x[["datetime"]], "POSIXct")
  if (is.null(min_overlap)) min_overlap <- if (hourly) 100L else 30L
  args <- .neighbor_arguments(n_neighbors, max_distance_km, min_overlap, min_r2)
  if (is.null(variables)) {
    variables <- intersect(c("temp_dry_c", "temp_dew_c", "temp_max_prev_c", "temp_min_prev_c",
                             "temp_max_c", "temp_min_c", "temp_mean_c", "humid_rel_pct",
                             "pressure_station_hpa", "wind_speed_ms"), names(x))
    if (!length(variables)) {
      stop("`x` has no variable that can be filled from neighbours; name `variables`.",
           call. = FALSE)
    }
  } else {
    variables <- .validate_character_filter(variables, "variables")
    unknown <- setdiff(variables, names(x))
    if (length(unknown)) {
      stop("Unknown variables: ", paste(unknown, collapse = ", "), ".", call. = FALSE)
    }
  }

  limits <- .qc_limits()
  report <- list()
  extra_rows <- list()
  for (v in variables) {
    m <- .neighbor_matrix(x, v)
    models <- .neighbor_models(m, args$n_neighbors, args$max_distance_km, args$min_overlap,
                               args$min_r2)
    range <- limits[[v]] %||% c(-Inf, Inf)
    values <- as.numeric(x[[v]])
    original <- values
    how <- x[[paste0(v, "_filled")]] %||% rep(NA_character_, nrow(x))
    for (i in seq_along(m$stations)) {
      if (is.null(models[[i]])) next
      prediction <- .neighbor_predict(m, models[[i]], range[[1]], range[[2]])
      rows <- which(m$row_station == i)
      # values flagged by inmet_qc() are left as they are
      todo <- rows[is.na(original[rows]) & !is.na(prediction$value[m$row_time[rows]])]
      values[todo] <- prediction$value[m$row_time[todo]]
      how[todo] <- "neighbor"
      report[[length(report) + 1L]] <- data.frame(
        variable = v, station_code = m$stations[[i]],
        neighbor_code = m$stations[models[[i]][, "neighbor"]], r2 = models[[i]][, "r2"],
        sigma = models[[i]][, "sigma"], n = models[[i]][, "n"],
        distance_km = models[[i]][, "distance"], row.names = NULL, stringsAsFactors = FALSE
      )
      if (add_rows) {
        present <- unique(m$row_time[rows])
        span <- range(present)
        absent <- setdiff(which(m$times >= m$times[[span[[1]]]] & m$times <= m$times[[span[[2]]]]),
                          present)
        absent <- absent[!is.na(prediction$value[absent])]
        if (length(absent)) {
          template <- x[rows[[1]], , drop = FALSE]
          new <- template[rep(1L, length(absent)), , drop = FALSE]
          unclassed <- unclass(new)
          for (name in setdiff(names(new), c(.inmet_id_columns(), "date", "time_zone"))) {
            unclassed[[name]] <- rep(if (is.numeric(unclassed[[name]])) NA_real_ else NA,
                                     length(absent))
          }
          if (m$hourly) {
            unclassed$datetime <- .POSIXct(m$times[absent] * 3600, tz = attr(x$datetime, "tzone")[1] %||% "UTC")
          } else {
            unclassed$date <- structure(m$times[absent], class = "Date")
          }
          unclassed[[v]] <- prediction$value[absent]
          unclassed[[paste0(v, "_filled")]] <- rep("neighbor", length(absent))
          extra_rows[[length(extra_rows) + 1L]] <- structure(
            unclassed, class = "data.frame", row.names = c(NA_integer_, -length(absent))
          )
        }
      }
    }
    x[[v]] <- values
    x[[paste0(v, "_filled")]] <- how
  }
  if (length(extra_rows)) x <- .add_neighbor_rows(x, extra_rows)
  attr(x, "neighbor_models") <- if (length(report)) do.call(rbind, report) else
    data.frame(variable = character(), station_code = character(), neighbor_code = character(),
               r2 = numeric(), sigma = numeric(), n = numeric(), distance_km = numeric())
  x
}

# Appends the new rows and restores the order by station and time.
.add_neighbor_rows <- function(x, extra) {
  classes <- class(x)
  models <- attr(x, "neighbor_models")
  plain <- as.data.frame(x)
  time_column <- if ("datetime" %in% names(plain)) "datetime" else "date"

  # rows made for several variables are the same row: one value per column
  new <- .safe_rbind(extra)
  key <- paste(new$station_code, as.numeric(new[[time_column]]))
  first <- !duplicated(key)
  merged <- new[first, , drop = FALSE]
  for (column in setdiff(names(new), c(.inmet_id_columns(), "date", "time_zone"))) {
    values <- new[[column]]
    best <- tapply(values, factor(key, levels = unique(key)), function(z) {
      z <- z[!is.na(z)]
      if (length(z)) z[[1]] else z[NA_integer_][[1]]
    })
    merged[[column]] <- as.vector(best)
  }
  combined <- .safe_rbind(list(plain, merged))
  combined <- combined[order(match(combined$station_code, unique(plain$station_code)),
                             combined[[time_column]]), , drop = FALSE]
  rownames(combined) <- NULL
  class(combined) <- classes
  attr(combined, "neighbor_models") <- models
  combined
}

#' Spatial quality control against neighbouring stations
#'
#' Flags values that disagree with what the neighbouring stations predict: a
#' station is regressed on each neighbour (see [inmet_fill_neighbors()]), and
#' a value is flagged `"spatial"` when it departs from the prediction by more
#' than `threshold` standard errors of the regression. It catches errors that
#' the single-station checks of [inmet_qc()] cannot, such as a drifting or
#' stuck sensor that still looks plausible.
#'
#' @inheritParams inmet_fill_neighbors
#' @param x Hourly or daily data of several stations, with `station_code`,
#'   `latitude` and `longitude`.
#' @param variables Variables to check. Default: air temperature, dew point,
#'   humidity and pressure.
#' @param threshold Number of standard errors that makes a value suspect
#'   (default 4).
#' @param min_difference Smallest absolute difference (in the unit of the
#'   variable) that can be flagged, so that very tight regressions do not flag
#'   trivial differences. Default 0.
#' @param min_neighbors Minimum number of neighbours with a value at that time.
#'
#' @return `x` with `"spatial"` added to the `<variable>_flag` column (created
#'   if it does not exist; several checks are separated by commas, as in
#'   [inmet_qc()]). The attribute `spatial_summary` gives the number of values
#'   checked and flagged per variable.
#'
#' @details
#' Flagged values are only candidates: the neighbour may be the wrong one,
#' and real local events (a thunderstorm cold pool) differ from the
#' neighbours. Values already flagged are ignored as neighbours and are not
#' checked again. [inmet_daily()] leaves out every flagged value.
#'
#' @examples
#' set.seed(2)
#' time <- seq(as.POSIXct("2020-01-01", tz = "UTC"), by = "hour", length.out = 24 * 30)
#' base <- 20 + 6 * sin(2 * pi * as.numeric(time) / 86400)
#' make <- function(code, lat) {
#'   data.frame(station_code = code, latitude = lat, longitude = -51, datetime = time,
#'              temp_dry_c = base + rnorm(length(time), 0, 0.3))
#' }
#' x <- rbind(make("A", -30), make("B", -30.2), make("C", -30.4))
#' x$temp_dry_c[x$station_code == "A"][100] <- 40
#' checked <- inmet_qc_spatial(x, "temp_dry_c")
#' attr(checked, "spatial_summary")
#' @seealso [inmet_qc()], [inmet_fill_neighbors()]
#' @export
inmet_qc_spatial <- function(x, variables = NULL, threshold = 4, min_difference = 0,
                             n_neighbors = 5L, max_distance_km = 150, min_overlap = NULL,
                             min_r2 = 0.8, min_neighbors = 2L) {
  if (.is_no_data(x)) return(x)
  threshold <- .validate_number(threshold, "threshold", 0, Inf)
  min_difference <- .validate_number(min_difference, "min_difference", 0, Inf)
  min_neighbors <- .validate_positive_integer(min_neighbors, "min_neighbors")
  hourly <- is.data.frame(x) && inherits(x[["datetime"]], "POSIXct")
  if (is.null(min_overlap)) min_overlap <- if (hourly) 100L else 30L
  args <- .neighbor_arguments(n_neighbors, max_distance_km, min_overlap, min_r2)
  if (is.null(variables)) {
    variables <- intersect(c("temp_dry_c", "temp_dew_c", "humid_rel_pct", "pressure_station_hpa"),
                           names(x))
    if (!length(variables)) {
      stop("`x` has no variable that can be checked; name `variables`.", call. = FALSE)
    }
  } else {
    variables <- .validate_character_filter(variables, "variables")
    unknown <- setdiff(variables, names(x))
    if (length(unknown)) {
      stop("Unknown variables: ", paste(unknown, collapse = ", "), ".", call. = FALSE)
    }
  }

  summary <- list()
  for (v in variables) {
    m <- .neighbor_matrix(x, v)
    models <- .neighbor_models(m, args$n_neighbors, args$max_distance_km, args$min_overlap,
                               args$min_r2)
    flag <- x[[paste0(v, "_flag")]] %||% rep(NA_character_, nrow(x))
    flagged_now <- rep(FALSE, nrow(x))
    checked <- 0L
    has_value <- !is.na(m$w[cbind(m$row_station, m$row_time)])
    for (i in seq_along(m$stations)) {
      if (is.null(models[[i]])) next
      model <- models[[i]]
      rows <- which(m$row_station == i & has_value)
      times <- m$row_time[rows]
      observed <- m$w[cbind(i, times)]
      # a value is suspect only if every neighbour with a value disagrees with
      # it: one neighbour with a wrong value then cannot flag the others
      available <- rep(0L, length(rows))
      disagree <- rep(0L, length(rows))
      for (k in seq_len(nrow(model))) {
        neighbor <- m$w[model[k, "neighbor"], times]
        have <- !is.na(neighbor)
        difference <- observed - (model[k, "intercept"] + model[k, "slope"] * neighbor)
        bad <- have & abs(difference) > threshold * max(model[k, "sigma"], 1e-9) &
          abs(difference) > min_difference
        available <- available + have
        disagree <- disagree + bad
      }
      usable <- available >= min_neighbors
      checked <- checked + sum(usable)
      flagged_now[rows[usable & disagree == available]] <- TRUE
    }
    flag[flagged_now] <- ifelse(is.na(flag[flagged_now]), "spatial",
                                paste(flag[flagged_now], "spatial", sep = ","))
    x[[paste0(v, "_flag")]] <- flag
    summary[[length(summary) + 1L]] <- data.frame(
      variable = v, checked = checked, flagged = sum(flagged_now),
      percent = if (checked) round(100 * sum(flagged_now) / checked, 3) else NA_real_,
      stringsAsFactors = FALSE
    )
  }
  attr(x, "spatial_summary") <- do.call(rbind, summary)
  x
}
