#' Test a series for abrupt changes (homogeneity)
#'
#' Tests whether a yearly (or other regular) series of each station has a
#' sudden shift in its mean, as caused by a change of sensor, site or
#' procedure, with the tests of Pettitt, the Standard Normal Homogeneity Test
#' (SNHT, Alexandersson 1986) and Buishand's range test.
#'
#' @param x A data frame with the series: one row per station and period, in
#'   any order. Use yearly values, for example from [inmet_indices()] or the
#'   yearly mean of [inmet_monthly()].
#' @param variable Numeric column to test.
#' @param time Name of the column that orders the values. Default: the first
#'   of `period`, `month`, `date`, `block`, `year` present.
#' @param tests Any of `"pettitt"`, `"snht"` and `"buishand"`.
#' @param alpha Significance level for the `homogeneous` column.
#' @param nsim Number of Monte Carlo simulations for the p-values of SNHT and
#'   Buishand (Pettitt uses an asymptotic formula).
#' @param seed Random seed of the simulations. The seed of the session is not
#'   changed.
#' @param min_n Minimum number of non-missing values (default 10).
#'
#' @return A data frame with one row per station and test: `station_code`,
#'   `test`, `n`, `statistic`, `p_value`, `change_at` (the last period before
#'   the change), `shift` (mean after minus mean before) and `homogeneous`
#'   (`p_value >= alpha`).
#'
#' @details
#' A significant result flags a candidate for inspection, not a proof of an
#' error: real climate shifts (such as a regime change) are detected too.
#' The tests assume independent values, so apply them to yearly values, not
#' to monthly values with seasonality. Compare with neighbouring stations
#' before correcting anything.
#'
#' @examples
#' set.seed(1)
#' yearly <- data.frame(station_code = "A001", year = 1990:2019,
#'                      temp = c(rnorm(15, 20), rnorm(15, 21.5)))
#' inmet_homogeneity(yearly, "temp", nsim = 500)
#' @export
inmet_homogeneity <- function(x, variable, time = NULL,
                              tests = c("pettitt", "snht", "buishand"),
                              alpha = 0.05, nsim = 1000L, seed = 1L, min_n = 10L) {
  tests <- match.arg(tests, several.ok = TRUE)
  alpha <- .validate_number(alpha, "alpha", 0, 1)
  nsim <- .validate_positive_integer(nsim, "nsim")
  min_n <- .validate_positive_integer(min_n, "min_n")
  if (!is.data.frame(x)) stop("`x` must be a data frame.", call. = FALSE)
  if (!is.character(variable) || length(variable) != 1L || !variable %in% names(x)) {
    stop("`variable` must be the name of a column of `x`.", call. = FALSE)
  }
  if (is.null(time)) {
    time <- intersect(c("period", "month", "date", "block", "year"), names(x))[1]
  }
  if (is.na(time) || !time %in% names(x)) {
    stop("`time` must name a column that orders the values.", call. = FALSE)
  }
  station <- if ("station_code" %in% names(x)) x$station_code else rep("", nrow(x))
  value <- as.numeric(x[[variable]])
  when <- x[[time]]

  # simulated statistics are shared by all stations of the same length
  saved_seed <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
  on.exit({
    if (is.null(saved_seed)) {
      if (exists(".Random.seed", envir = globalenv())) rm(".Random.seed", envir = globalenv())
    } else assign(".Random.seed", saved_seed, envir = globalenv())
  }, add = TRUE)
  set.seed(seed)
  simulated <- list()
  null_distribution <- function(n, which) {
    key <- paste(which, n)
    if (is.null(simulated[[key]])) {
      statistic <- if (which == "snht") .snht_statistic else .buishand_statistic
      simulated[[key]] <<- vapply(seq_len(nsim), function(i) statistic(stats::rnorm(n))$value,
                                  numeric(1))
    }
    simulated[[key]]
  }

  rows <- list()
  for (code in unique(station)) {
    index <- which(station == code & !is.na(value) & !is.na(when))
    index <- index[order(when[index])]
    series <- value[index]
    n <- length(series)
    if (n < min_n || stats::sd(series) == 0) next
    for (test in tests) {
      result <- switch(test,
        pettitt = .pettitt(series),
        snht = .snht_statistic(series),
        buishand = .buishand_statistic(series)
      )
      p <- if (test == "pettitt") result$p else {
        (1 + sum(null_distribution(n, test) >= result$value)) / (nsim + 1)
      }
      k <- result$at
      rows[[length(rows) + 1L]] <- data.frame(
        station_code = code, test = test, n = n, statistic = result$value, p_value = p,
        change_at = I(list(when[index][[k]])),
        shift = mean(series[(k + 1):n]) - mean(series[1:k]),
        homogeneous = p >= alpha, stringsAsFactors = FALSE
      )
    }
  }
  if (!length(rows)) {
    return(data.frame(station_code = character(), test = character(), n = integer(),
                      statistic = numeric(), p_value = numeric(), change_at = numeric(),
                      shift = numeric(), homogeneous = logical()))
  }
  out <- do.call(rbind, rows)
  change <- do.call(c, out$change_at)
  out$change_at <- change
  rownames(out) <- NULL
  out
}

# Pettitt (1979): U_t = sum_{i<=t} sum_{j>t} sign(x_i - x_j).
.pettitt <- function(x) {
  n <- length(x)
  ranks <- rank(x)
  u <- 2 * cumsum(ranks) - seq_len(n) * (n + 1)
  u <- u[-n]
  k <- which.max(abs(u))
  statistic <- abs(u[[k]])
  list(value = statistic, at = k,
       p = min(1, 2 * exp(-6 * statistic^2 / (n^3 + n^2))))
}

.snht_statistic <- function(x) {
  n <- length(x)
  z <- (x - mean(x)) / stats::sd(x)
  k <- seq_len(n - 1L)
  left <- cumsum(z)[k] / k
  right <- (sum(z) - cumsum(z)[k]) / (n - k)
  t <- k * left^2 + (n - k) * right^2
  list(value = max(t), at = which.max(t))
}

.buishand_statistic <- function(x) {
  n <- length(x)
  s <- cumsum(x - mean(x))
  list(value = (max(s) - min(s)) / (stats::sd(x) * sqrt(n)),
       at = max(min(which.max(abs(s)), n - 1L), 1L))
}

#' Standardized Precipitation Evapotranspiration Index
#'
#' Computes the SPEI of Vicente-Serrano et al. (2010): like the SPI
#' ([inmet_spi()]), but for the climatic water balance (precipitation minus
#' potential evapotranspiration), so it also responds to temperature.
#'
#' @param x A data frame as returned by [inmet_monthly()] with `month`,
#'   `precip_mm` and potential evapotranspiration in `pet_column` (add it with
#'   [inmet_pet_thornthwaite()], or sum the daily `et0_mm` of [inmet_et0()]
#'   into a monthly column).
#' @param scale Number of months accumulated.
#' @param pet_column Name of the column with potential evapotranspiration in
#'   mm per month.
#' @param min_years Minimum number of accumulations of each calendar month
#'   that a station needs; otherwise its SPEI is `NA`.
#'
#' @return `x` with the new column `spei` (and the attribute `spei_scale`).
#'   Values below -1 are dry and above 1 are wet.
#'
#' @details
#' For each station and calendar month, a three-parameter log-logistic
#' distribution is fitted to the accumulated water balance by probability
#' weighted moments and transformed to a standard normal variable.
#' Accumulations with any missing month are `NA`.
#'
#' @examples
#' set.seed(1)
#' monthly <- data.frame(
#'   station_code = "A001",
#'   month = seq(as.Date("1990-01-01"), by = "month", length.out = 360),
#'   precip_mm = stats::rgamma(360, 2, 0.015), pet_mm = 80 + stats::rnorm(360, 0, 10)
#' )
#' head(inmet_spei(monthly, scale = 3)[, c("month", "spei")], 6)
#' @seealso [inmet_spi()], [inmet_pet_thornthwaite()]
#' @export
inmet_spei <- function(x, scale = 3L, pet_column = "pet_mm", min_years = 20L) {
  if (.is_no_data(x)) return(x)
  scale <- .validate_positive_integer(scale, "scale")
  min_years <- .validate_positive_integer(min_years, "min_years")
  if (!is.data.frame(x) || !inherits(x[["month"]], "Date") ||
      !all(c("precip_mm", pet_column) %in% names(x))) {
    stop("`x` must be the output of inmet_monthly(), with `month`, `precip_mm` and `",
         pet_column, "`.", call. = FALSE)
  }
  station <- if ("station_code" %in% names(x)) x$station_code else rep("", nrow(x))
  balance <- as.numeric(x$precip_mm) - as.numeric(x[[pet_column]])
  spei <- rep(NA_real_, nrow(x))
  for (rows in split(seq_len(nrow(x)), match(station, unique(station)))) {
    months <- x$month[rows]
    timeline <- seq(min(months), max(months), by = "month")
    series <- rep(NA_real_, length(timeline))
    place <- match(months, timeline)
    series[place] <- balance[rows]
    accumulated <- as.numeric(stats::filter(series, rep(1, scale), sides = 1))
    calendar <- as.integer(format(timeline, "%m"))
    index <- rep(NA_real_, length(timeline))
    for (m in 1:12) {
      here <- which(calendar == m & !is.na(accumulated))
      if (length(here) >= min_years) index[here] <- .spei_loglogistic(accumulated[here])
    }
    spei[rows] <- index[place]
  }
  x$spei <- spei
  attr(x, "spei_scale") <- scale
  x
}

# Standard normal score of the values under a log-logistic distribution fitted
# by probability weighted moments, as in Vicente-Serrano et al. (2010),
# doi:10.1175/2009JCLI2909.1.
.spei_loglogistic <- function(values) {
  n <- length(values)
  sorted <- sort(values)
  i <- seq_len(n)
  f <- (i - 0.35) / n
  w0 <- mean(sorted)
  w1 <- mean((1 - f) * sorted)
  w2 <- mean((1 - f)^2 * sorted)
  beta <- (2 * w1 - w0) / (6 * w1 - w0 - 6 * w2)
  if (!is.finite(beta) || beta <= 0) return(rep(NA_real_, n))
  g1 <- gamma(1 + 1 / beta)
  g2 <- gamma(1 - 1 / beta)
  alpha <- (w0 - 2 * w1) * beta / (g1 * g2)
  gamma0 <- w0 - alpha * g1 * g2
  if (!is.finite(alpha) || alpha <= 0) return(rep(NA_real_, n))
  probability <- 1 / (1 + (alpha / (values - gamma0))^beta)
  probability[values <= gamma0] <- 1e-6
  stats::qnorm(pmin(pmax(probability, 1e-6), 1 - 1e-6))
}

# Rolling sums over three consecutive months, closing the year.
.quarters <- function(x) {
  x + c(x[-1], x[1]) + c(x[-(1:2)], x[1:2])
}

#' Bioclimatic variables
#'
#' The 19 standard bioclimatic variables (BIO1 to BIO19, as in WorldClim)
#' from the monthly climatological normals of each station, widely used in
#' species distribution modelling.
#'
#' @param normals The result of [inmet_normals()], with `temp_max_mean_c`,
#'   `temp_min_mean_c` and `precip_mm`. A station needs all 12 calendar
#'   months, otherwise its values are `NA`.
#'
#' @return A data frame with one row per station: `station_code` and `bio1` to
#'   `bio19`:
#'
#' | Variable | Definition |
#' |---|---|
#' | `bio1` | Annual mean temperature |
#' | `bio2` | Mean diurnal range |
#' | `bio3` | Isothermality (`bio2 / bio7 * 100`) |
#' | `bio4` | Temperature seasonality (standard deviation of the monthly mean temperature, times 100) |
#' | `bio5`, `bio6`, `bio7` | Maximum temperature of the warmest month, minimum of the coldest month, and their range |
#' | `bio8` to `bio11` | Mean temperature of the wettest, driest, warmest and coldest quarter |
#' | `bio12` | Annual precipitation |
#' | `bio13`, `bio14` | Precipitation of the wettest and driest month |
#' | `bio15` | Precipitation seasonality (coefficient of variation, %) |
#' | `bio16` to `bio19` | Precipitation of the wettest, driest, warmest and coldest quarter |
#'
#' @examples
#' months <- data.frame(station_code = "A001", month_of_year = 1:12, n_years = 30,
#'                      temp_max_mean_c = 22 + 8 * cos((1:12 - 1) * pi / 6),
#'                      temp_min_mean_c = 12 + 8 * cos((1:12 - 1) * pi / 6),
#'                      precip_mm = rep(c(150, 100, 60, 30), 3))
#' inmet_bioclim(months)
#' @seealso [inmet_normals()], [inmet_koppen()]
#' @export
inmet_bioclim <- function(normals) {
  needed <- c("station_code", "month_of_year", "temp_max_mean_c", "temp_min_mean_c", "precip_mm")
  if (!is.data.frame(normals) || !all(needed %in% names(normals))) {
    stop("`normals` must be the output of inmet_normals() with: ",
         paste(setdiff(needed, names(normals)), collapse = ", "), ".", call. = FALSE)
  }
  codes <- unique(normals$station_code)
  rows <- lapply(codes, function(code) {
    d <- normals[normals$station_code == code, , drop = FALSE]
    d <- d[match(1:12, d$month_of_year), , drop = FALSE]
    tmax <- as.numeric(d$temp_max_mean_c)
    tmin <- as.numeric(d$temp_min_mean_c)
    rain <- as.numeric(d$precip_mm)
    out <- stats::setNames(rep(NA_real_, 19), paste0("bio", 1:19))
    if (anyNA(tmax) || anyNA(tmin) || anyNA(rain)) return(c(station_code = code, as.list(out)))
    tmean <- (tmax + tmin) / 2
    q_temp <- .quarters(tmean) / 3
    q_rain <- .quarters(rain)
    # quarter that starts in month i
    pick <- function(score, fun) {
      which(score == fun(score))[[1]]
    }
    out[["bio1"]] <- mean(tmean)
    out[["bio2"]] <- mean(tmax - tmin)
    out[["bio7"]] <- max(tmax) - min(tmin)
    out[["bio3"]] <- if (out[["bio7"]] > 0) 100 * out[["bio2"]] / out[["bio7"]] else NA_real_
    out[["bio4"]] <- 100 * stats::sd(tmean)
    out[["bio5"]] <- max(tmax)
    out[["bio6"]] <- min(tmin)
    out[["bio8"]] <- q_temp[[pick(q_rain, max)]]
    out[["bio9"]] <- q_temp[[pick(q_rain, min)]]
    out[["bio10"]] <- max(q_temp)
    out[["bio11"]] <- min(q_temp)
    out[["bio12"]] <- sum(rain)
    out[["bio13"]] <- max(rain)
    out[["bio14"]] <- min(rain)
    out[["bio15"]] <- if (mean(rain) > 0) 100 * stats::sd(rain) / mean(rain) else NA_real_
    out[["bio16"]] <- max(q_rain)
    out[["bio17"]] <- min(q_rain)
    out[["bio18"]] <- q_rain[[pick(q_temp, max)]]
    out[["bio19"]] <- q_rain[[pick(q_temp, min)]]
    c(station_code = code, as.list(out))
  })
  out <- do.call(rbind, lapply(rows, as.data.frame, stringsAsFactors = FALSE))
  rownames(out) <- NULL
  out
}

#' Koeppen-Geiger climate classification
#'
#' Classifies the climate of each station with the Koeppen-Geiger system, as
#' updated by Peel et al. (2007), from its 12 monthly normals of temperature
#' and precipitation.
#'
#' @param normals The result of [inmet_normals()], with `temp_mean_c` (or
#'   `temp_max_mean_c` and `temp_min_mean_c`) and `precip_mm`, and the
#'   `latitude` of the station (to tell summer from winter). Add it from
#'   [inmet_stations()] if missing. A station needs all 12 calendar months.
#' @param latitude Optional named numeric vector of latitudes by station code,
#'   used when `normals` has no `latitude` column.
#'
#' @return A data frame with one row per station: `station_code`, `koppen`
#'   (the code, such as `"Cfa"`) and `description`. Stations with incomplete
#'   normals give `NA`.
#'
#' @details
#' Summer is the warmer half of the year (October to March in the southern
#' hemisphere, April to September in the northern one). The rules are those
#' of Peel et al. (2007), Table 1; for example `Af` is the equatorial
#' rainforest climate and `Cfa` the humid subtropical one of southern Brazil.
#'
#' @examples
#' months <- data.frame(station_code = "A801", month_of_year = 1:12, latitude = -30,
#'                      temp_mean_c = c(25.5, 25.3, 23.8, 20.5, 17.2, 14.6, 14.5, 15.7,
#'                                      17.4, 20, 22, 24),
#'                      precip_mm = c(100, 120, 120, 100, 100, 130, 130, 120, 150, 120, 100, 90))
#' inmet_koppen(months)
#' @seealso [inmet_normals()], [inmet_bioclim()]
#' @export
inmet_koppen <- function(normals, latitude = NULL) {
  has_mean <- "temp_mean_c" %in% names(normals)
  has_range <- all(c("temp_max_mean_c", "temp_min_mean_c") %in% names(normals))
  if (!is.data.frame(normals) || !all(c("station_code", "month_of_year", "precip_mm") %in% names(normals)) ||
      !(has_mean || has_range)) {
    stop("`normals` must be the output of inmet_normals() with `precip_mm` and ",
         "`temp_mean_c` (or `temp_max_mean_c` and `temp_min_mean_c`).", call. = FALSE)
  }
  codes <- unique(normals$station_code)
  lat <- if ("latitude" %in% names(normals)) {
    stats::setNames(normals$latitude[match(codes, normals$station_code)], codes)
  } else if (!is.null(latitude)) {
    if (is.null(names(latitude))) stop("`latitude` must be named by station code.", call. = FALSE)
    latitude[codes]
  } else {
    stop("`normals` needs a `latitude` column, or give `latitude`.", call. = FALSE)
  }
  result <- vapply(codes, function(code) {
    d <- normals[normals$station_code == code, , drop = FALSE]
    d <- d[match(1:12, d$month_of_year), , drop = FALSE]
    temperature <- if (has_mean) as.numeric(d$temp_mean_c) else
      (as.numeric(d$temp_max_mean_c) + as.numeric(d$temp_min_mean_c)) / 2
    .koppen_code(temperature, as.numeric(d$precip_mm), unname(lat[[code]]))
  }, character(1), USE.NAMES = FALSE)
  out <- data.frame(station_code = codes, koppen = result,
                    description = unname(.koppen_description(result)),
                    stringsAsFactors = FALSE)
  out
}

.koppen_code <- function(t, p, latitude) {
  if (anyNA(t) || anyNA(p) || is.na(latitude)) return(NA_character_)
  # Peel et al. (2007): summer is the warmer of the two six-month periods
  # ONDJFM and AMJJAS (the hemisphere only breaks an exact tie).
  april_september <- 4:9
  october_march <- c(10:12, 1:3)
  difference <- mean(t[april_september]) - mean(t[october_march])
  northern <- if (difference == 0) latitude >= 0 else difference > 0
  summer <- if (northern) april_september else october_march
  winter <- setdiff(1:12, summer)
  t_ann <- mean(t)
  p_ann <- sum(p)
  t_hot <- max(t)
  t_cold <- min(t)
  months10 <- sum(t > 10)
  share_summer <- if (p_ann > 0) sum(p[summer]) / p_ann else 0.5
  share_winter <- if (p_ann > 0) sum(p[winter]) / p_ann else 0.5
  p_threshold <- if (share_winter >= 0.7) 2 * t_ann else if (share_summer >= 0.7) 2 * t_ann + 28 else 2 * t_ann + 14

  if (t_hot < 10) return(if (t_hot > 0) "ET" else "EF")
  if (p_ann < 10 * p_threshold) {
    first <- if (p_ann < 5 * p_threshold) "BW" else "BS"
    return(paste0(first, if (t_ann >= 18) "h" else "k"))
  }
  p_dry <- min(p)
  if (t_cold >= 18) {
    if (p_dry >= 60) return("Af")
    return(if (p_ann >= 25 * (100 - p_dry)) "Am" else "Aw")
  }
  p_sdry <- min(p[summer])
  p_wdry <- min(p[winter])
  p_swet <- max(p[summer])
  p_wwet <- max(p[winter])
  main <- if (t_cold > 0) "C" else "D"
  dry_summer <- p_sdry < 40 && p_sdry < p_wwet / 3
  dry_winter <- p_wdry < p_swet / 10
  # when both hold, "w" is assigned if the summer half-year is the wetter one
  second <- if (dry_summer && dry_winter) {
    if (sum(p[summer]) > sum(p[winter])) "w" else "s"
  } else if (dry_summer) "s" else if (dry_winter) "w" else "f"
  third <- if (t_hot >= 22) "a" else if (months10 >= 4) "b" else if (t_cold >= -38) "c" else "d"
  paste0(main, second, third)
}

.koppen_description <- function(code) {
  names <- c(
    Af = "Tropical rainforest", Am = "Tropical monsoon", Aw = "Tropical savanna",
    BWh = "Hot desert", BWk = "Cold desert", BSh = "Hot semi-arid", BSk = "Cold semi-arid",
    Csa = "Mediterranean, hot summer", Csb = "Mediterranean, warm summer",
    Csc = "Mediterranean, cold summer", Cwa = "Humid subtropical, dry winter",
    Cwb = "Subtropical highland, dry winter", Cwc = "Cold subtropical highland, dry winter",
    Cfa = "Humid subtropical", Cfb = "Oceanic", Cfc = "Subpolar oceanic",
    Dsa = "Continental, dry hot summer", Dsb = "Continental, dry warm summer",
    Dsc = "Subarctic, dry summer", Dsd = "Subarctic, dry summer, very cold winter",
    Dwa = "Continental, dry winter, hot summer", Dwb = "Continental, dry winter, warm summer",
    Dwc = "Subarctic, dry winter", Dwd = "Subarctic, dry winter, very cold winter",
    Dfa = "Continental, hot summer", Dfb = "Continental, warm summer",
    Dfc = "Subarctic", Dfd = "Subarctic, very cold winter",
    ET = "Tundra", EF = "Ice cap"
  )
  out <- unname(names[code])
  out[is.na(out)] <- NA_character_
  stats::setNames(out, code)
}
