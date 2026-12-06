#' Block maxima (or minima) of hourly or daily data
#'
#' Extracts one extreme value per station and block (calendar or hydrological
#' year) from the output of [inmet_read()] or [inmet_daily()], for extreme
#' value analysis with [inmet_gev_fit()], [inmet_return_levels()] and
#' [inmet_idf()].
#'
#' @param x Hourly data ([inmet_read()]) with `datetime`, or daily data
#'   ([inmet_daily()]) with `date`.
#' @param variable Numeric column to analyse.
#' @param duration Number of consecutive hours (hourly data) or days (daily
#'   data) over which the variable is accumulated or averaged before taking
#'   the extreme. `1` uses the values as they are.
#' @param type `"max"` (default) or `"min"`.
#' @param start_month First month of the block: `1` for calendar years, or for
#'   instance `10` for a hydrological year from October to September. The
#'   block is labelled with the year in which it starts.
#' @param min_valid Minimum fraction of the hours (or days) of a block with a
#'   value; incomplete blocks are dropped, because their maximum is biased
#'   low.
#' @param tz Time zone defining the blocks of hourly data; `"auto"` (default)
#'   uses each station's local time (needs the `state` column), see
#'   [inmet_daily()]. Ignored for daily data.
#'
#' @return A data frame with one row per station and block: `station_code`,
#'   `block` (year in which the block starts), `value` (the extreme),
#'   `date` (when the extreme window ended, in local time for hourly data)
#'   and `valid_fraction`. The attributes `variable`, `duration` and `type`
#'   record the choices.
#'
#' @details
#' For `precip_mm` the window is a *sum* (depth in mm over `duration`);
#' for every other variable it is the *mean* over the window. A window needs
#' all its values; flagged values (see [inmet_qc()]) are ignored. A window is
#' assigned to the block of the hour in which it ends.
#'
#' @examples
#' hourly <- rmet_example
#' inmet_annual_maxima(hourly, "precip_mm", duration = 6, min_valid = 0, tz = "UTC")
#' @seealso [inmet_return_levels()], [inmet_idf()], [inmet_gev_fit()]
#' @export
inmet_annual_maxima <- function(x, variable = "precip_mm", duration = 1L,
                                type = c("max", "min"), start_month = 1L,
                                min_valid = 0.8, tz = "auto") {
  type <- match.arg(type)
  duration <- .validate_positive_integer(duration, "duration")
  start_month <- .validate_positive_integer(start_month, "start_month")
  if (start_month > 12L) stop("`start_month` must be between 1 and 12.", call. = FALSE)
  min_valid <- .validate_number(min_valid, "min_valid", 0, 1)
  if (!is.character(variable) || length(variable) != 1L) {
    stop("`variable` must be one column name.", call. = FALSE)
  }
  if (.is_no_data(x)) return(.empty_maxima(variable, duration, type))
  if (!is.data.frame(x) || !variable %in% names(x)) {
    stop("`x` must be a data frame with the column `", variable, "`.", call. = FALSE)
  }
  hourly <- inherits(x[["datetime"]], "POSIXct")
  if (!hourly && !inherits(x[["date"]], "Date")) {
    stop("`x` needs a POSIXct `datetime` or a Date `date` column.", call. = FALSE)
  }

  values <- as.numeric(x[[variable]])
  flag <- x[[paste0(variable, "_flag")]]
  if (!is.null(flag)) values[!is.na(flag)] <- NA_real_
  station <- if ("station_code" %in% names(x)) x$station_code else rep("", nrow(x))
  step <- if (hourly) 3600 else 86400
  index <- if (hourly) round(as.numeric(x$datetime) / step) else as.numeric(x$date)
  zone <- if (hourly) .row_time_zones(x, tz) else NULL
  use_sum <- identical(variable, "precip_mm")

  pieces <- lapply(split(seq_len(nrow(x)), match(station, unique(station))), function(rows) {
    .station_maxima(index[rows], values[rows], duration, use_sum, type, start_month,
                    min_valid, hourly, zone[rows[[1]]],
                    station[rows[[1]]])
  })
  out <- do.call(rbind, pieces)
  if (is.null(out) || !nrow(out)) return(.empty_maxima(variable, duration, type))
  rownames(out) <- NULL
  structure(out, variable = variable, duration = duration, type = type)
}

.empty_maxima <- function(variable, duration, type) {
  structure(
    data.frame(station_code = character(), block = integer(),
               value = numeric(), date = as.Date(character()),
               valid_fraction = numeric(), stringsAsFactors = FALSE),
    variable = variable, duration = duration, type = type
  )
}

# Maxima of one station. `index` is the hour (or day) number of each value.
.station_maxima <- function(index, values, duration, use_sum, type, start_month,
                            min_valid, hourly, zone, code) {
  keep <- !is.na(index)
  index <- index[keep]
  values <- values[keep]
  if (!length(index)) return(NULL)  # nothing to analyse (all times missing)
  first <- min(index)
  grid <- rep(NA_real_, max(index) - first + 1)
  grid[index - first + 1] <- values
  present <- !is.na(grid)
  n <- length(grid)
  csum <- cumsum(c(0, ifelse(present, grid, 0)))
  ccount <- cumsum(c(0, present))

  # window ending at position i covers i - duration + 1 .. i
  ends <- seq_len(n)
  starts <- pmax(ends - duration + 1L, 1L)
  window_sum <- csum[ends + 1L] - csum[starts]
  complete <- (ccount[ends + 1L] - ccount[starts]) == duration & ends >= duration
  window <- if (use_sum) window_sum else window_sum / duration
  window[!complete] <- NA_real_

  # local time of each position decides the block
  step <- if (hourly) 3600 else 86400
  position_time <- (first + ends - 1) * step
  local <- if (hourly) {
    as.POSIXlt(.POSIXct(position_time - 1800, tz = "UTC"), tz = zone)
  } else {
    as.POSIXlt(.POSIXct(position_time, tz = "UTC"), tz = "UTC")
  }
  year <- local$year + 1900L
  month <- local$mon + 1L
  block <- ifelse(month >= start_month, year, year - 1L)

  # share of observed values per block, against the length of the block
  blocks <- sort(unique(block))
  observed <- as.numeric(rowsum(as.numeric(present), block, reorder = TRUE)[, 1])
  block_days <- vapply(blocks, function(b) {
    start <- as.Date(sprintf("%04d-%02d-01", b, start_month))
    as.numeric(seq(start, by = "year", length.out = 2L)[[2]] - start)
  }, numeric(1))
  expected <- block_days * (if (hourly) 24 else 1)
  valid_fraction <- pmin(observed / expected, 1)

  out <- lapply(seq_along(blocks), function(k) {
    if (valid_fraction[[k]] < min_valid) return(NULL)
    pos <- which(block == blocks[[k]] & !is.na(window))
    if (!length(pos)) return(NULL)
    w <- window[pos]
    best <- if (type == "max") which.max(w) else which.min(w)
    when <- as.Date(format(local[pos[[best]]]))
    data.frame(station_code = code, block = blocks[[k]], value = w[[best]],
               date = when, valid_fraction = valid_fraction[[k]],
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# ---------------------------------------------------------------------------
# Generalized extreme value distribution
# ---------------------------------------------------------------------------

.gev_quantile <- function(p, mu, sigma, xi) {
  y <- -log(p)
  if (abs(xi) < 1e-8) return(mu - sigma * log(y))
  mu + sigma / xi * (y^(-xi) - 1)
}

.gev_cdf <- function(x, mu, sigma, xi) {
  s <- (x - mu) / sigma
  if (abs(xi) < 1e-8) return(exp(-exp(-s)))
  z <- pmax(1 + xi * s, 0)
  ifelse(z > 0, exp(-z^(-1 / xi)), if (xi > 0) 0 else 1)
}

# Negative log-likelihood (finite penalty outside the support so that
# optimisers can recover).
.gev_nll <- function(mu, sigma, xi, x) {
  if (!is.finite(sigma) || sigma <= 0) return(1e10)
  s <- (x - mu) / sigma
  if (abs(xi) < 1e-8) return(length(x) * log(sigma) + sum(s + exp(-s)))
  z <- 1 + xi * s
  if (any(z <= 0)) return(1e10)
  length(x) * log(sigma) + (1 + 1 / xi) * sum(log(z)) + sum(z^(-1 / xi))
}

# Martins and Stedinger (2000, doi:10.1029/1999WR900330) geophysical prior on
# the shape: Beta(p = 6, q = 9) on (-0.5, 0.5) in THEIR convention k (Hosking:
# k = -xi, k > 0 is the bounded Weibull type), pi(k) ~ (0.5 + k)^5 (0.5 - k)^8
# with E[k] = -0.10. In terms of the usual xi = -k this is
# (0.5 - xi)^5 (0.5 + xi)^8, with mean xi = +0.10 (a moderately heavy tail).
# Returns the negative log prior, a penalty that keeps short records away from
# absurd shapes.
.gev_penalty <- function(xi) {
  if (xi <= -0.5 || xi >= 0.5) return(1e10)
  -(5 * log(0.5 - xi) + 8 * log(0.5 + xi))
}

# Sample L-moments (Hosking, 1990) from the probability weighted moments.
.lmoments <- function(x) {
  x <- sort(x)
  n <- length(x)
  i <- seq_len(n)
  b0 <- mean(x)
  b1 <- sum((i - 1) / (n - 1) * x) / n
  b2 <- sum((i - 1) * (i - 2) / ((n - 1) * (n - 2)) * x) / n
  c(l1 = b0, l2 = 2 * b1 - b0, t3 = (6 * b2 - 6 * b1 + b0) / (2 * b1 - b0))
}

# GEV parameters by the method of L-moments (Hosking et al., 1985); the
# result uses the shape xi = -k.
.gev_lmom <- function(x) {
  l <- .lmoments(x)
  cc <- 2 / (3 + l[["t3"]]) - log(2) / log(3)
  k <- 7.8590 * cc + 2.9554 * cc^2
  # The approximation above is good to about 1e-3; a few Newton steps solve
  # t3 = 2 (1 - 3^-k) / (1 - 2^-k) - 3 exactly (it agrees with lmom::pelgev).
  if (abs(k) >= 1e-6) {
    f <- function(k) 2 * expm1(-k * log(3)) / expm1(-k * log(2)) - 3 - l[["t3"]]
    for (step in 1:4) {
      slope <- (f(k + 1e-6) - f(k - 1e-6)) / 2e-6
      k <- k - f(k) / slope
    }
  }
  if (abs(k) < 1e-6) {
    sigma <- l[["l2"]] / log(2)
    return(c(mu = l[["l1"]] - 0.5772157 * sigma, sigma = sigma, xi = 0))
  }
  sigma <- l[["l2"]] * k / ((1 - 2^(-k)) * gamma(1 + k))
  mu <- l[["l1"]] - sigma * (1 - gamma(1 + k)) / k
  c(mu = mu, sigma = sigma, xi = -k)
}

.gumbel_moment_start <- function(x) {
  sigma <- stats::sd(x) * sqrt(6) / pi
  c(mu = mean(x) - 0.5772157 * sigma, sigma = sigma, xi = 0)
}

#' Fit the generalized extreme value distribution
#'
#' Fits the GEV distribution (or its Gumbel special case) to block maxima by
#' maximum likelihood, generalized maximum likelihood or L-moments.
#'
#' @param x Numeric vector of block maxima, for example the `value` column of
#'   [inmet_annual_maxima()]. Missing values are dropped. At least 5 values
#'   are needed, and far more for stable estimates of the shape.
#' @param method `"ml"` (maximum likelihood, default), `"gml"` (generalized
#'   maximum likelihood of Martins and Stedinger, 2000: a prior on the shape
#'   that stabilises short records) or `"lmom"` (L-moments, which are robust
#'   for short records but give no likelihood-based uncertainty).
#' @param dist `"gev"` (default; the shape is estimated) or `"gumbel"` (the
#'   shape is fixed at zero).
#'
#' @return An object of class `rmet_gev`: a list with `par` (named `loc`,
#'   `scale`, `shape`; the shape is positive for heavy upper tails),
#'   `vcov` (covariance matrix of the parameters from the observed
#'   information, `NA` for `"lmom"`), `nll` (negative log-likelihood), `n`,
#'   `method`, `dist`, `converged`, `shape_pvalue` (likelihood ratio test of
#'   the shape being zero, for `dist = "gev"` and non-`"lmom"` methods) and
#'   the data `x`.
#'
#' @examples
#' set.seed(1)
#' x <- rmet_rgev(40, loc = 50, scale = 10, shape = 0.1)
#' fit <- inmet_gev_fit(x)
#' fit
#' inmet_return_level(fit, c(10, 50, 100))
#' @seealso [inmet_return_level()], [inmet_return_levels()],
#'   [inmet_annual_maxima()]
#' @export
inmet_gev_fit <- function(x, method = c("ml", "gml", "lmom"), dist = c("gev", "gumbel")) {
  method <- match.arg(method)
  dist <- match.arg(dist)
  if (!is.numeric(x)) stop("`x` must be numeric.", call. = FALSE)
  x <- as.numeric(x[is.finite(x)])
  if (length(x) < 5L) stop("At least 5 values are needed to fit a GEV.", call. = FALSE)
  if (stats::sd(x) == 0) stop("All values are identical.", call. = FALSE)

  fit <- .fit_gev(x, method, dist)
  if (dist == "gev" && method != "lmom") {
    gumbel <- .fit_gev(x, "ml", "gumbel")
    stat <- 2 * (gumbel$nll - .gev_nll(fit$par[[1]], fit$par[[2]], fit$par[[3]], x))
    fit$shape_pvalue <- stats::pchisq(max(stat, 0), 1, lower.tail = FALSE)
  } else {
    fit$shape_pvalue <- NA_real_
  }
  structure(c(fit, list(n = length(x), method = method, dist = dist, x = x)),
            class = "rmet_gev")
}

.fit_gev <- function(x, method, dist) {
  free_shape <- dist == "gev"
  starts <- list(.gumbel_moment_start(x))
  lmom <- tryCatch(.gev_lmom(x), error = function(e) NULL)
  if (!is.null(lmom) && all(is.finite(lmom)) && lmom[["sigma"]] > 0) starts <- c(list(lmom), starts)

  if (method == "lmom") {
    par <- if (!is.null(lmom) && all(is.finite(lmom)) && lmom[["sigma"]] > 0) lmom else starts[[1]]
    if (!free_shape) {
      l <- .lmoments(x)
      sigma <- l[["l2"]] / log(2)
      par <- c(mu = l[["l1"]] - 0.5772157 * sigma, sigma = sigma, xi = 0)
    }
    names(par) <- c("loc", "scale", "shape")
    return(list(par = par, vcov = matrix(NA_real_, 3, 3, dimnames = list(names(par), names(par))),
                nll = .gev_nll(par[[1]], par[[2]], par[[3]], x), converged = TRUE))
  }

  penalty <- if (method == "gml" && free_shape) .gev_penalty else function(xi) 0
  objective <- function(p) {
    xi <- if (free_shape) p[[3]] else 0
    .gev_nll(p[[1]], exp(p[[2]]), xi, x) + penalty(xi)
  }
  best <- NULL
  for (s in starts) {
    start <- if (free_shape) c(s[[1]], log(s[[2]]), s[[3]]) else c(s[[1]], log(s[[2]]))
    if (!free_shape) start <- c(start, 0)
    if (objective(start) >= 1e10) {
      start <- c(.gumbel_moment_start(x)[[1]], log(.gumbel_moment_start(x)[[2]]), 0)
    }
    result <- .optimise_gev(objective, start, free_shape)
    if (is.null(best) || result$value < best$value) best <- result
  }
  par <- c(loc = best$par[[1]], scale = exp(best$par[[2]]),
           shape = if (free_shape) best$par[[3]] else 0)
  natural <- function(p) {
    xi <- if (free_shape) p[[3]] else 0
    .gev_nll(p[[1]], p[[2]], xi, x) + penalty(xi)
  }
  index <- if (free_shape) 1:3 else 1:2
  hessian <- tryCatch(stats::optimHess(par[index], function(p) {
    natural(if (free_shape) p else c(p, 0))
  }), error = function(e) NULL)
  vcov <- matrix(NA_real_, 3, 3, dimnames = list(names(par), names(par)))
  if (!is.null(hessian) && all(is.finite(hessian))) {
    inverse <- tryCatch(solve(hessian), error = function(e) NULL)
    if (!is.null(inverse) && all(diag(inverse) > 0)) vcov[index, index] <- inverse
  }
  list(par = par, vcov = vcov,
       nll = .gev_nll(par[[1]], par[[2]], par[[3]], x),
       converged = best$convergence == 0L && best$value < 1e10)
}

# Nelder-Mead with a restart, then the same for the free-shape case. The
# fixed-shape (Gumbel) case optimises only the first two parameters.
.optimise_gev <- function(objective, start, free_shape) {
  control <- list(maxit = 5000, reltol = 1e-13)
  if (free_shape) {
    result <- stats::optim(start, objective, method = "Nelder-Mead", control = control)
    stats::optim(result$par, objective, method = "Nelder-Mead", control = control)
  } else {
    result <- stats::optim(start[1:2], function(p) objective(c(p, 0)),
                           method = "Nelder-Mead", control = control)
    result <- stats::optim(result$par, function(p) objective(c(p, 0)),
                           method = "Nelder-Mead", control = control)
    result$par <- c(result$par, 0)
    result
  }
}

#' @export
print.rmet_gev <- function(x, ...) {
  cat("<rmet GEV fit> ", x$n, " maxima, ", x$dist, ", method ", x$method, "\n", sep = "")
  se <- sqrt(diag(x$vcov))
  table <- data.frame(estimate = x$par, std_error = unname(se))
  print(round(table, 4))
  if (!is.na(x$shape_pvalue)) {
    cat("Likelihood ratio test of shape = 0 (Gumbel): p = ",
        format.pval(x$shape_pvalue, digits = 3), "\n", sep = "")
  }
  if (!x$converged) cat("Warning: the optimiser did not converge.\n")
  invisible(x)
}

#' Simulate from the GEV distribution
#'
#' Random values from the generalized extreme value distribution, with the
#' parametrisation of [inmet_gev_fit()]: positive `shape` is a heavy upper
#' tail. Useful for simulation studies and examples.
#'
#' @param n Number of values.
#' @param loc,scale,shape Location, scale (positive) and shape.
#' @return A numeric vector.
#' @examples
#' set.seed(2)
#' rmet_rgev(5, loc = 100, scale = 20, shape = 0.1)
#' @export
rmet_rgev <- function(n, loc = 0, scale = 1, shape = 0) {
  n <- .validate_positive_integer(n, "n")
  scale <- .validate_number(scale, "scale", 0, Inf)
  if (scale <= 0) stop("`scale` must be positive.", call. = FALSE)
  loc <- .validate_number(loc, "loc")
  shape <- .validate_number(shape, "shape")
  p <- stats::runif(n)
  vapply(p, .gev_quantile, numeric(1), mu = loc, sigma = scale, xi = shape)
}

#' Return levels of a fitted GEV
#'
#' The value expected to be exceeded on average once every `return_period`
#' blocks (years, for annual maxima), with a confidence interval.
#'
#' @param fit An `rmet_gev` object from [inmet_gev_fit()].
#' @param return_period Return periods in blocks (years).
#' @param level Confidence level of the interval.
#' @param ci `"delta"` (default; normal approximation by the delta method,
#'   fast but symmetric and often too narrow for long return periods),
#'   `"profile"` (profile likelihood, asymmetric and more reliable; needs a
#'   likelihood-based fit) or `"none"`.
#'
#' @return A data frame with `return_period`, `level` (the return level) and
#'   `lower` and `upper` (`NA` if they could not be computed, for example with
#'   `method = "lmom"`).
#'
#' @examples
#' set.seed(1)
#' fit <- inmet_gev_fit(rmet_rgev(50, loc = 80, scale = 15, shape = 0.1))
#' inmet_return_level(fit, c(10, 100))
#' inmet_return_level(fit, 100, ci = "profile")
#' @seealso [inmet_gev_fit()], [inmet_return_levels()]
#' @export
inmet_return_level <- function(fit, return_period = c(2, 5, 10, 25, 50, 100),
                               level = 0.95, ci = c("delta", "profile", "none")) {
  if (!inherits(fit, "rmet_gev")) stop("`fit` must come from inmet_gev_fit().", call. = FALSE)
  ci <- match.arg(ci)
  level <- .validate_number(level, "level", 0, 1)
  if (!is.numeric(return_period) || !length(return_period) || anyNA(return_period) ||
      any(return_period <= 1)) {
    stop("`return_period` must be numbers greater than 1.", call. = FALSE)
  }
  par <- fit$par
  estimate <- vapply(return_period, function(T) {
    .gev_quantile(1 - 1 / T, par[[1]], par[[2]], par[[3]])
  }, numeric(1))
  lower <- upper <- rep(NA_real_, length(return_period))

  free <- fit$dist == "gev"
  used <- if (free) 1:3 else 1:2
  if (ci == "delta" && !anyNA(fit$vcov[used, used])) {
    z <- stats::qnorm(1 - (1 - level) / 2)
    for (k in seq_along(return_period)) {
      p <- 1 - 1 / return_period[[k]]
      grad <- vapply(1:3, function(j) {
        if (j == 3L && !free) return(0)
        h <- 1e-6 * max(abs(par[[j]]), 1e-2)
        up <- down <- par
        up[[j]] <- up[[j]] + h
        down[[j]] <- down[[j]] - h
        (.gev_quantile(p, up[[1]], up[[2]], up[[3]]) -
           .gev_quantile(p, down[[1]], down[[2]], down[[3]])) / (2 * h)
      }, numeric(1))
      variance <- as.numeric(t(grad[used]) %*% fit$vcov[used, used] %*% grad[used])
      if (is.finite(variance) && variance >= 0) {
        lower[[k]] <- estimate[[k]] - z * sqrt(variance)
        upper[[k]] <- estimate[[k]] + z * sqrt(variance)
      }
    }
  } else if (ci == "profile" && fit$method != "lmom") {
    for (k in seq_along(return_period)) {
      bounds <- .profile_interval(fit, return_period[[k]], level)
      lower[[k]] <- bounds[[1]]
      upper[[k]] <- bounds[[2]]
    }
  }
  data.frame(return_period = return_period, level = estimate, lower = lower, upper = upper)
}

# Profile likelihood interval of the return level of period T: the values
# whose deviance from the maximum is below the chi-square quantile.
.profile_interval <- function(fit, T, level) {
  x <- fit$x
  p <- 1 - 1 / T
  free <- fit$dist == "gev"
  penalty <- if (fit$method == "gml" && free) .gev_penalty else function(xi) 0
  best <- fit$nll + penalty(fit$par[[3]])
  cutoff <- stats::qchisq(level, 1) / 2
  se <- suppressWarnings(sqrt(max(diag(fit$vcov), na.rm = TRUE)))
  estimate <- .gev_quantile(p, fit$par[[1]], fit$par[[2]], fit$par[[3]])
  scale <- if (is.finite(se) && se > 0) se else stats::sd(x)

  profile <- function(r) {
    objective <- function(q) {
      sigma <- exp(q[[1]])
      xi <- if (free) q[[2]] else 0
      y <- -log(p)
      mu <- if (abs(xi) < 1e-8) r + sigma * log(y) else r - sigma / xi * (y^(-xi) - 1)
      .gev_nll(mu, sigma, xi, x) + penalty(xi)
    }
    start <- c(log(fit$par[[2]]), fit$par[[3]])
    if (free) {
      stats::optim(start, objective, method = "Nelder-Mead",
                   control = list(maxit = 2000, reltol = 1e-12))$value
    } else {
      stats::optim(start[1], function(q) objective(c(q, 0)), method = "BFGS")$value
    }
  }
  deviance <- function(r) profile(r) - best - cutoff
  find <- function(direction) {
    step <- scale
    for (i in seq_len(25)) {
      edge <- estimate + direction * step * 2^(i - 1) / 2
      value <- tryCatch(deviance(edge), error = function(e) NA_real_)
      if (is.finite(value) && value > 0) {
        return(tryCatch(
          stats::uniroot(deviance, sort(c(estimate, edge)), tol = 1e-6 * scale)$root,
          error = function(e) NA_real_
        ))
      }
    }
    NA_real_
  }
  c(find(-1), find(1))
}

#' Return levels per station
#'
#' Fits the GEV to the block maxima of each station and gives return levels
#' with confidence intervals.
#'
#' @param maxima A data frame from [inmet_annual_maxima()], or hourly or daily
#'   data (then the maxima are computed with `variable`, `duration` and the
#'   further arguments).
#' @param return_period,level,ci See [inmet_return_level()].
#' @param method,dist See [inmet_gev_fit()]. The default here is `"gml"`,
#'   which is safer for the record lengths of weather stations.
#' @param min_blocks Minimum number of blocks for a station to be fitted
#'   (default 15; return levels for long return periods from shorter records
#'   are very uncertain).
#' @param variable,duration,... Passed to [inmet_annual_maxima()] when `maxima`
#'   is not already a table of maxima.
#'
#' @return A data frame with one row per station and return period:
#'   `station_code`, `n_blocks`, `loc`, `scale`, `shape`, `shape_pvalue`,
#'   `return_period`, `level`, `lower` and `upper`. Stations with too few
#'   blocks are omitted, with a warning.
#'
#' @examples
#' set.seed(3)
#' maxima <- data.frame(
#'   station_code = "A001", block = 1990:2024,
#'   value = rmet_rgev(35, loc = 70, scale = 15, shape = 0.1)
#' )
#' inmet_return_levels(maxima, return_period = c(10, 50, 100))
#' @seealso [inmet_annual_maxima()], [inmet_gev_fit()], [inmet_idf()]
#' @export
inmet_return_levels <- function(maxima, return_period = c(2, 5, 10, 25, 50, 100),
                                level = 0.95, ci = c("delta", "profile", "none"),
                                method = c("gml", "ml", "lmom"),
                                dist = c("gev", "gumbel"), min_blocks = 15L,
                                variable = "precip_mm", duration = 1L, ...) {
  method <- match.arg(method)
  dist <- match.arg(dist)
  ci <- match.arg(ci)
  min_blocks <- .validate_positive_integer(min_blocks, "min_blocks")
  if (!is.data.frame(maxima)) stop("`maxima` must be a data frame.", call. = FALSE)
  if (!all(c("block", "value") %in% names(maxima))) {
    maxima <- inmet_annual_maxima(maxima, variable = variable, duration = duration, ...)
  }
  if (!"station_code" %in% names(maxima)) maxima$station_code <- ""
  empty <- data.frame(station_code = character(), n_blocks = integer(), loc = numeric(),
                      scale = numeric(), shape = numeric(), shape_pvalue = numeric(),
                      return_period = numeric(), level = numeric(), lower = numeric(),
                      upper = numeric())
  if (!nrow(maxima)) return(empty)

  rows <- list()
  skipped <- character()
  for (code in unique(maxima$station_code)) {
    values <- maxima$value[maxima$station_code == code]
    values <- values[is.finite(values)]
    if (length(values) < min_blocks || length(values) < 5L || stats::sd(values) == 0) {
      skipped <- c(skipped, code)
      next
    }
    fit <- inmet_gev_fit(values, method = method, dist = dist)
    table <- inmet_return_level(fit, return_period, level, ci)
    rows[[length(rows) + 1L]] <- data.frame(
      station_code = code, n_blocks = length(values), loc = fit$par[[1]],
      scale = fit$par[[2]], shape = fit$par[[3]], shape_pvalue = fit$shape_pvalue,
      table, row.names = NULL, stringsAsFactors = FALSE
    )
  }
  if (length(skipped)) {
    warning("Not enough blocks (", min_blocks, " needed) for: ",
            paste(skipped, collapse = ", "), call. = FALSE)
  }
  if (!length(rows)) return(empty)
  do.call(rbind, rows)
}

#' Intensity-duration-frequency curves
#'
#' Builds the intensity-duration-frequency (IDF) relation of the rainfall of
#' each station from hourly precipitation: annual maxima of the rainfall depth
#' over several durations, a GEV fit for each duration and the resulting
#' return levels.
#'
#' @param x Hourly data from [inmet_read()] with `precip_mm`.
#' @param durations Durations in hours.
#' @param return_period Return periods in years.
#' @param method,dist,min_blocks See [inmet_return_levels()].
#' @param monotone If `TRUE` (default), the depth for a given return period is
#'   made non-decreasing with duration, as it must be physically (separate
#'   fits can cross for short records).
#' @param min_valid,tz,start_month See [inmet_annual_maxima()].
#'
#' @return A data frame with one row per station, duration and return period:
#'   `station_code`, `duration_h`, `return_period`, `n_blocks`, `depth_mm`
#'   and `intensity_mm_h` (depth divided by duration).
#'
#' @details
#' Hourly INMET data are accumulated in hours aligned to the observation
#' times, so the maxima are not the true sliding-window maxima of continuous
#' records (they are, here, for every start hour). Short durations therefore
#' underestimate sub-hourly storms; for durations under one hour INMET hourly
#' data cannot be used. Check `n_blocks`: IDF curves from fewer than 15 to 20
#' years are uncertain, especially for return periods above 25 years.
#'
#' @examples
#' \donttest{
#' idf <- inmet_idf(rmet_example, durations = c(1, 6, 24), min_blocks = 1, tz = "UTC",
#'                  min_valid = 0)
#' }
#' @seealso [inmet_annual_maxima()], [inmet_return_levels()]
#' @export
inmet_idf <- function(x, durations = c(1, 2, 3, 6, 12, 24),
                      return_period = c(2, 5, 10, 25, 50, 100),
                      method = c("gml", "ml", "lmom"), dist = c("gev", "gumbel"),
                      min_blocks = 15L, monotone = TRUE, min_valid = 0.8,
                      tz = "auto", start_month = 1L) {
  method <- match.arg(method)
  dist <- match.arg(dist)
  monotone <- .validate_flag(monotone, "monotone")
  if (!is.numeric(durations) || !length(durations) || anyNA(durations) ||
      any(durations < 1) || any(durations != floor(durations))) {
    stop("`durations` must be whole numbers of hours.", call. = FALSE)
  }
  durations <- sort(unique(durations))
  pieces <- lapply(durations, function(d) {
    maxima <- inmet_annual_maxima(x, "precip_mm", duration = d, min_valid = min_valid,
                                  tz = tz, start_month = start_month)
    fitted <- suppressWarnings(inmet_return_levels(
      maxima, return_period, ci = "none", method = method, dist = dist,
      min_blocks = min_blocks
    ))
    if (!nrow(fitted)) return(NULL)
    data.frame(station_code = fitted$station_code, duration_h = d,
               return_period = fitted$return_period, n_blocks = fitted$n_blocks,
               depth_mm = fitted$level, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, pieces)
  if (is.null(out)) {
    return(data.frame(station_code = character(), duration_h = numeric(),
                      return_period = numeric(), n_blocks = integer(),
                      depth_mm = numeric(), intensity_mm_h = numeric()))
  }
  out <- out[order(out$station_code, out$return_period, out$duration_h), , drop = FALSE]
  if (monotone) {
    key <- paste(out$station_code, out$return_period)
    out$depth_mm <- stats::ave(out$depth_mm, key, FUN = cummax)
  }
  out$intensity_mm_h <- out$depth_mm / out$duration_h
  rownames(out) <- NULL
  out
}
