#' Peaks over a threshold
#'
#' Extracts the independent peaks above a threshold from hourly or daily
#' data, the input of the peaks-over-threshold analysis of extremes
#' ([inmet_gpd_fit()], [inmet_pot_return_levels()]). Exceedances that belong
#' to the same event are declustered by the runs method: events separated by
#' fewer than `run` consecutive values at or below the threshold are one
#' cluster, represented by its largest value.
#'
#' @param x Hourly data ([inmet_read()], with `datetime`) or daily data
#'   ([inmet_daily()], with `date`).
#' @param variable Numeric column to analyse. Flagged values (see
#'   [inmet_qc()]) are ignored.
#' @param threshold A single number, or `NULL` to use the quantile
#'   `probability` of each station. For `precip_mm` the quantile is taken over
#'   wet hours or days only (values above 0), the usual choice.
#' @param probability Quantile used when `threshold` is `NULL`.
#' @param run Number of consecutive non-exceedances that separates two
#'   clusters, in hours or days (default 24 for hourly and 3 for daily data).
#' @param type `"max"` (default; peaks above the threshold) or `"min"` (lows
#'   below it: values are analysed as `-x`).
#'
#' @return A data frame with one row per cluster peak: `station_code`, `time`
#'   (`datetime` or `date` of the peak), `value` (as in the data), `excess`
#'   (distance from the threshold, positive) and `threshold`. The attribute
#'   `exposure` is a data frame with the `threshold` and the observed length
#'   in `years` of each station (needed for return levels).
#'
#' @details
#' The threshold trades bias against variance: too low and the generalized
#' Pareto approximation fails, too high and few peaks remain. Check the
#' stability of the fitted shape for several thresholds with
#' [inmet_gpd_stability()].
#'
#' @examples
#' set.seed(1)
#' daily <- data.frame(station_code = "A001",
#'                     date = seq(as.Date("2000-01-01"), by = "day", length.out = 3650),
#'                     precip_mm = stats::rexp(3650, 0.2) * (stats::runif(3650) < 0.3))
#' peaks <- inmet_pot(daily, "precip_mm", probability = 0.95)
#' head(peaks)
#' @seealso [inmet_gpd_fit()], [inmet_pot_return_levels()],
#'   [inmet_annual_maxima()]
#' @export
inmet_pot <- function(x, variable = "precip_mm", threshold = NULL, probability = 0.95,
                      run = NULL, type = c("max", "min")) {
  type <- match.arg(type)
  probability <- .validate_number(probability, "probability", 0, 1)
  if (!is.null(threshold)) threshold <- .validate_number(threshold, "threshold")
  if (!is.character(variable) || length(variable) != 1L) {
    stop("`variable` must be one column name.", call. = FALSE)
  }
  if (.is_no_data(x)) return(.empty_peaks())
  if (!is.data.frame(x) || !variable %in% names(x)) {
    stop("`x` must be a data frame with the column `", variable, "`.", call. = FALSE)
  }
  hourly <- inherits(x[["datetime"]], "POSIXct")
  if (!hourly && !inherits(x[["date"]], "Date")) {
    stop("`x` needs a POSIXct `datetime` or a Date `date` column.", call. = FALSE)
  }
  run <- if (is.null(run)) (if (hourly) 24L else 3L) else .validate_positive_integer(run, "run")

  values <- as.numeric(x[[variable]])
  flag <- x[[paste0(variable, "_flag")]]
  if (!is.null(flag)) values[!is.na(flag)] <- NA_real_
  if (type == "min") values <- -values
  station <- if ("station_code" %in% names(x)) x$station_code else rep("", nrow(x))
  step <- if (hourly) 3600 else 86400
  time <- if (hourly) as.numeric(x$datetime) else as.numeric(x$date) * 86400
  index <- round(time / step)

  peaks <- list()
  exposure <- list()
  for (code in unique(station)) {
    rows <- which(station == code & !is.na(index))
    v <- values[rows]
    ok <- !is.na(v)
    if (!any(ok)) next
    u <- if (is.null(threshold)) {
      pool <- if (identical(variable, "precip_mm") && type == "max") v[ok & v > 0] else v[ok]
      if (!length(pool)) next
      unname(stats::quantile(pool, probability))
    } else if (type == "min") -threshold else threshold
    years <- sum(ok) * step / (365.25 * 86400)
    exposure[[length(exposure) + 1L]] <- data.frame(
      station_code = code, threshold = if (type == "min") -u else u, years = years,
      stringsAsFactors = FALSE
    )
    above <- which(ok & v > u)
    if (!length(above)) next
    position <- index[rows][above]
    ordering <- order(position)
    above <- above[ordering]
    position <- position[ordering]
    cluster <- cumsum(c(1L, diff(position) > run))
    top <- vapply(split(seq_along(above), cluster), function(i) i[[which.max(v[above][i])]], integer(1))
    chosen <- rows[above[top]]
    when <- if (hourly) .POSIXct(time[chosen], tz = "UTC") else as.Date(time[chosen] / 86400)
    peaks[[length(peaks) + 1L]] <- data.frame(
      station_code = code, time = when,
      value = if (type == "min") -values[chosen] else values[chosen],
      excess = values[chosen] - u, threshold = if (type == "min") -u else u,
      stringsAsFactors = FALSE
    )
  }
  out <- if (length(peaks)) do.call(rbind, peaks) else .empty_peaks()
  rownames(out) <- NULL
  attr(out, "exposure") <- if (length(exposure)) do.call(rbind, exposure) else
    data.frame(station_code = character(), threshold = numeric(), years = numeric())
  attr(out, "variable") <- variable
  attr(out, "type") <- type
  out
}

.empty_peaks <- function() {
  structure(
    data.frame(station_code = character(), time = as.Date(character()), value = numeric(),
               excess = numeric(), threshold = numeric(), stringsAsFactors = FALSE),
    exposure = data.frame(station_code = character(), threshold = numeric(), years = numeric()),
    variable = NA_character_, type = "max"
  )
}

.gpd_nll <- function(sigma, xi, y) {
  if (!is.finite(sigma) || sigma <= 0) return(1e10)
  if (abs(xi) < 1e-8) return(length(y) * log(sigma) + sum(y) / sigma)
  z <- 1 + xi * y / sigma
  if (any(z <= 0)) return(1e10)
  length(y) * log(sigma) + (1 + 1 / xi) * sum(log(z))
}

#' Fit the generalized Pareto distribution
#'
#' Maximum likelihood fit of the generalized Pareto distribution (GPD) to the
#' excesses over a threshold.
#'
#' @param excess Numeric vector of excesses (positive values: the value minus
#'   the threshold), such as the `excess` column of [inmet_pot()].
#' @param dist `"gpd"` (default) or `"exponential"` (shape fixed at zero).
#'
#' @return An object of class `rmet_gpd`: `par` (`scale`, `shape`; positive
#'   shape means a heavy tail), `vcov`, `nll`, `n`, `converged` and `excess`.
#'
#' @examples
#' set.seed(2)
#' y <- stats::rexp(200, 0.1)
#' inmet_gpd_fit(y)
#' @seealso [inmet_pot()], [inmet_pot_return_levels()]
#' @export
inmet_gpd_fit <- function(excess, dist = c("gpd", "exponential")) {
  dist <- match.arg(dist)
  if (!is.numeric(excess)) stop("`excess` must be numeric.", call. = FALSE)
  y <- as.numeric(excess[is.finite(excess)])
  if (length(y) < 10L) stop("At least 10 excesses are needed to fit a GPD.", call. = FALSE)
  if (any(y < 0)) stop("`excess` must not be negative.", call. = FALSE)
  if (stats::sd(y) == 0) stop("All excesses are identical.", call. = FALSE)

  m <- mean(y)
  v <- stats::var(y)
  xi0 <- min(max(0.5 * (1 - m^2 / v), -0.4), 0.4)
  sigma0 <- 0.5 * m * (m^2 / v + 1)
  free <- dist == "gpd"
  objective <- function(p) .gpd_nll(exp(p[[1]]), if (free) p[[2]] else 0, y)
  start <- if (free) c(log(sigma0), xi0) else log(m)
  if (!free) {
    fit <- stats::optim(start, objective, method = "BFGS")
  } else {
    fit <- stats::optim(start, objective, method = "Nelder-Mead",
                        control = list(maxit = 5000, reltol = 1e-13))
    fit <- stats::optim(fit$par, objective, method = "Nelder-Mead",
                        control = list(maxit = 5000, reltol = 1e-13))
  }
  par <- c(scale = exp(fit$par[[1]]), shape = if (free) fit$par[[2]] else 0)
  vcov <- matrix(NA_real_, 2, 2, dimnames = list(names(par), names(par)))
  natural <- function(p) .gpd_nll(p[[1]], if (free) p[[2]] else 0, y)
  hessian <- tryCatch(stats::optimHess(par[seq_len(if (free) 2 else 1)], natural),
                      error = function(e) NULL)
  if (!is.null(hessian) && all(is.finite(hessian))) {
    inverse <- tryCatch(solve(hessian), error = function(e) NULL)
    if (!is.null(inverse) && all(diag(inverse) > 0)) {
      index <- seq_len(if (free) 2 else 1)
      vcov[index, index] <- inverse
      if (!free) vcov[2, ] <- vcov[, 2] <- 0
    }
  }
  structure(list(par = par, vcov = vcov, nll = natural(par), n = length(y),
                 dist = dist, converged = fit$convergence == 0L && fit$value < 1e10,
                 excess = y),
            class = "rmet_gpd")
}

#' @export
print.rmet_gpd <- function(x, ...) {
  cat("<rmet GPD fit> ", x$n, " excesses, ", x$dist, "\n", sep = "")
  table <- data.frame(estimate = x$par, std_error = sqrt(diag(x$vcov)))
  print(round(table, 4))
  if (!x$converged) cat("Warning: the optimiser did not converge.\n")
  invisible(x)
}

# Return level of period T years for a fit with `rate` peaks per year.
.gpd_return_level <- function(T, threshold, sigma, xi, rate) {
  m <- T * rate
  if (abs(xi) < 1e-8) return(threshold + sigma * log(m))
  threshold + sigma / xi * (m^xi - 1)
}

#' Return levels from peaks over a threshold
#'
#' Fits the generalized Pareto distribution to the peaks of each station and
#' converts it to return levels, with delta-method confidence intervals that
#' include the uncertainty of the rate of peaks.
#'
#' @param peaks The result of [inmet_pot()].
#' @param return_period Return periods in years.
#' @param level Confidence level.
#' @param dist See [inmet_gpd_fit()].
#' @param min_peaks Minimum number of peaks for a station (default 30).
#'
#' @return A data frame with one row per station and return period:
#'   `station_code`, `threshold`, `n_peaks`, `rate` (peaks per year), `scale`,
#'   `shape`, `return_period`, `level`, `lower` and `upper`.
#'
#' @examples
#' set.seed(3)
#' daily <- data.frame(station_code = "A001",
#'                     date = seq(as.Date("1990-01-01"), by = "day", length.out = 365 * 30),
#'                     precip_mm = stats::rexp(365 * 30, 0.2) * (stats::runif(365 * 30) < 0.3))
#' peaks <- inmet_pot(daily, probability = 0.97)
#' inmet_pot_return_levels(peaks, c(10, 50))
#' @seealso [inmet_pot()], [inmet_return_levels()]
#' @export
inmet_pot_return_levels <- function(peaks, return_period = c(2, 5, 10, 25, 50, 100),
                                    level = 0.95, dist = c("gpd", "exponential"),
                                    min_peaks = 30L) {
  dist <- match.arg(dist)
  min_peaks <- .validate_positive_integer(min_peaks, "min_peaks")
  level <- .validate_number(level, "level", 0, 1)
  exposure <- attr(peaks, "exposure")
  if (!is.data.frame(peaks) || is.null(exposure)) {
    stop("`peaks` must be the result of inmet_pot().", call. = FALSE)
  }
  if (!is.numeric(return_period) || !length(return_period) || anyNA(return_period) ||
      any(return_period <= 0)) {
    stop("`return_period` must be positive numbers of years.", call. = FALSE)
  }
  z <- stats::qnorm(1 - (1 - level) / 2)
  sign <- if (identical(attr(peaks, "type"), "min")) -1 else 1
  rows <- list()
  skipped <- character()
  for (code in unique(exposure$station_code)) {
    info <- exposure[exposure$station_code == code, , drop = FALSE]
    excess <- peaks$excess[peaks$station_code == code]
    if (length(excess) < min_peaks || length(excess) < 10L || stats::sd(excess) == 0) {
      skipped <- c(skipped, code)
      next
    }
    fit <- inmet_gpd_fit(excess, dist)
    u <- sign * info$threshold[[1]]
    rate <- length(excess) / info$years[[1]]
    par <- c(rate, fit$par[[1]], fit$par[[2]])
    covariance <- matrix(0, 3, 3)
    covariance[1, 1] <- rate / info$years[[1]]
    covariance[2:3, 2:3] <- fit$vcov
    covariance[is.na(covariance)] <- NA_real_
    for (T in return_period) {
      estimate <- .gpd_return_level(T, u, par[[2]], par[[3]], par[[1]])
      grad <- vapply(1:3, function(j) {
        h <- 1e-6 * max(abs(par[[j]]), 1e-2)
        up <- down <- par
        up[[j]] <- up[[j]] + h
        down[[j]] <- down[[j]] - h
        (.gpd_return_level(T, u, up[[2]], up[[3]], up[[1]]) -
           .gpd_return_level(T, u, down[[2]], down[[3]], down[[1]])) / (2 * h)
      }, numeric(1))
      variance <- as.numeric(t(grad) %*% covariance %*% grad)
      half <- if (is.finite(variance) && variance >= 0) z * sqrt(variance) else NA_real_
      lo <- estimate - half
      hi <- estimate + half
      rows[[length(rows) + 1L]] <- data.frame(
        station_code = code, threshold = info$threshold[[1]], n_peaks = length(excess),
        rate = rate, scale = par[[2]], shape = par[[3]], return_period = T,
        level = if (sign < 0) -estimate else estimate,
        lower = if (sign < 0) -hi else lo, upper = if (sign < 0) -lo else hi,
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(skipped)) {
    warning("Not enough peaks (", min_peaks, " needed) for: ",
            paste(skipped, collapse = ", "), call. = FALSE)
  }
  if (!length(rows)) {
    return(data.frame(station_code = character(), threshold = numeric(), n_peaks = integer(),
                      rate = numeric(), scale = numeric(), shape = numeric(),
                      return_period = numeric(), level = numeric(), lower = numeric(),
                      upper = numeric()))
  }
  do.call(rbind, rows)
}

#' Threshold stability of the generalized Pareto fit
#'
#' Fits the GPD to the peaks over a range of thresholds, to help choosing one:
#' where the modified scale and the shape become stable, the GPD
#' approximation holds.
#'
#' @param x Hourly or daily data, as in [inmet_pot()] (for one station).
#' @param variable,run,type See [inmet_pot()].
#' @param probabilities Quantiles to use as thresholds.
#' @param plot Draw the shape against the threshold, with 95% intervals.
#'
#' @return A data frame with, for each threshold: `probability`, `threshold`,
#'   `n_peaks`, `shape`, `shape_se` and `mod_scale` (the scale minus shape
#'   times threshold, which is constant above a valid threshold). Returned
#'   invisibly when `plot = TRUE`.
#'
#' @examples
#' set.seed(4)
#' daily <- data.frame(station_code = "A001",
#'                     date = seq(as.Date("1990-01-01"), by = "day", length.out = 365 * 30),
#'                     precip_mm = stats::rexp(365 * 30, 0.2) * (stats::runif(365 * 30) < 0.3))
#' inmet_gpd_stability(daily, probabilities = c(0.9, 0.95, 0.98))
#' @seealso [inmet_pot()], [inmet_gpd_fit()]
#' @export
inmet_gpd_stability <- function(x, variable = "precip_mm", run = NULL,
                                probabilities = seq(0.8, 0.99, by = 0.01),
                                type = c("max", "min"), plot = FALSE) {
  type <- match.arg(type)
  plot <- .validate_flag(plot, "plot")
  if (!is.numeric(probabilities) || !length(probabilities) ||
      any(probabilities <= 0 | probabilities >= 1)) {
    stop("`probabilities` must be between 0 and 1.", call. = FALSE)
  }
  rows <- lapply(probabilities, function(p) {
    peaks <- inmet_pot(x, variable, probability = p, run = run, type = type)
    if (nrow(peaks) < 10L) return(NULL)
    excess <- peaks$excess
    if (stats::sd(excess) == 0) return(NULL)
    fit <- inmet_gpd_fit(excess)
    u <- unique(peaks$threshold)[[1]]
    data.frame(probability = p, threshold = u, n_peaks = nrow(peaks),
               shape = fit$par[["shape"]], shape_se = sqrt(fit$vcov[2, 2]),
               mod_scale = fit$par[["scale"]] - fit$par[["shape"]] * u)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(probability = numeric(), threshold = numeric(), n_peaks = integer(),
                      shape = numeric(), shape_se = numeric(), mod_scale = numeric())
  }
  if (plot && nrow(out)) {
    graphics::plot(out$threshold, out$shape, type = "b", pch = 16,
                   ylim = range(c(out$shape - 1.96 * out$shape_se,
                                  out$shape + 1.96 * out$shape_se), na.rm = TRUE),
                   xlab = "Threshold", ylab = "GPD shape")
    graphics::segments(out$threshold, out$shape - 1.96 * out$shape_se,
                       out$threshold, out$shape + 1.96 * out$shape_se)
    return(invisible(out))
  }
  out
}
