#' Prepare daily data for non-stationary extreme value models
#'
#' Turns daily INMET data into the data frame that the non-stationary
#' point-process models of the \pkg{margEVT} package expect: one row for every
#' calendar day (days without data become `NA`), the calendar year, and the
#' seasonal harmonics `cos1`, `sen1`, `cos2`, `sen2`, ... with the same
#' convention as `margEVT::seasonal_harmonics()`. Optionally keeps only the
#' longest run of consecutive years in which enough days were observed, the
#' rule used to build the `sp_mirante` data set of \pkg{margEVT}.
#'
#' @param x Daily data from [inmet_daily()] (or any data frame with a Date
#'   column `date`, a `station_code` and the columns to keep).
#' @param variable Column with the daily series to analyse (default
#'   `"precip_mm"`).
#' @param keep Further columns of `x` to carry along, such as covariates
#'   (for example `"temp_max_c"`).
#' @param harmonics Number of seasonal harmonics (default 2; 0 for none).
#' @param complete Minimum share of the days of the calendar year with a value
#'   (in `variable`) for a year to count as complete, from 0 to 1. Only the
#'   longest run of consecutive complete years is kept. Use 0 to keep every
#'   year.
#' @param period Length of the annual cycle in days (default 365.25).
#'
#' @return A data frame with `station_code`, `date`, `year`, `variable`, the
#'   `keep` columns and the harmonics, sorted by station and date. The
#'   attribute `completeness` holds the share of observed days of every year
#'   and station (before the selection of years).
#'
#' @details Every station is treated separately. A station with no year that
#'   reaches `complete` is dropped with a warning. Hours are not used here:
#'   build the daily series with [inmet_daily()] (and, if you wish, [inmet_qc()]
#'   first), then choose the threshold for the exceedances yourself, for
#'   example with [inmet_gpd_stability()].
#'
#' @examples
#' \dontrun{
#' h <- inmet_get(2015:2024, stations = "A701")
#' d <- inmet_daily(inmet_qc(h, action = "remove"), min_hours = 20)
#' evt <- inmet_evt_data(d, "precip_mm", keep = "temp_max_c")
#' # then, with margEVT:
#' # u <- quantile(evt$precip_mm, 0.95, na.rm = TRUE)
#' # fit <- margEVT::fit_nhpp(precip_mm ~ cos1 + sen1 + cos2 + sen2,
#' #                          data = evt, threshold = u)
#' }
#' @seealso [inmet_annual_maxima()], [inmet_pot()], [inmet_daily()]
#' @export
inmet_evt_data <- function(x, variable = "precip_mm", keep = NULL, harmonics = 2L,
                           complete = 0.9, period = 365.25) {
  if (!is.data.frame(x) || !inherits(x[["date"]], "Date")) {
    stop("`x` must be a data frame with a Date column `date` (see inmet_daily()).",
         call. = FALSE)
  }
  if (!is.character(variable) || length(variable) != 1L || !variable %in% names(x)) {
    stop("`variable` must be one column of `x`.", call. = FALSE)
  }
  keep <- .validate_character_filter(keep, "keep")
  missing_keep <- setdiff(keep, names(x))
  if (length(missing_keep)) {
    stop("Column(s) not in `x`: ", paste(missing_keep, collapse = ", "), call. = FALSE)
  }
  harmonics <- if (isTRUE(harmonics == 0)) 0L else .validate_positive_integer(harmonics, "harmonics")
  complete <- .validate_number(complete, "complete", 0, 1)
  period <- .validate_number(period, "period", 1, Inf)
  if (!"station_code" %in% names(x)) x$station_code <- rep("", nrow(x))
  x <- x[!is.na(x$date), , drop = FALSE]

  columns <- unique(c("date", variable, keep))
  pieces <- lapply(split(seq_len(nrow(x)), x$station_code), function(rows) {
    station <- x[rows, , drop = FALSE]
    calendar <- data.frame(date = seq(min(station$date), max(station$date), by = "day"))
    station <- station[!duplicated(station$date), columns, drop = FALSE]
    out <- merge(calendar, station, by = "date", all.x = TRUE, sort = TRUE)
    out$year <- as.integer(format(out$date, "%Y"))
    out
  })
  codes <- names(pieces)

  completeness <- list()
  selected <- list()
  for (i in seq_along(pieces)) {
    d <- pieces[[i]]
    years <- sort(unique(d$year))
    # share of the days of the calendar year (so a year that starts or ends
    # part-way, like the first year of a station, is incomplete)
    days_in_year <- ifelse((years %% 4L == 0L & years %% 100L != 0L) | years %% 400L == 0L, 366, 365)
    observed <- tapply(!is.na(d[[variable]]), d$year, sum)
    share <- as.numeric(observed) / days_in_year
    completeness[[i]] <- data.frame(station_code = codes[[i]], year = years,
                                    complete = share, stringsAsFactors = FALSE)
    ok <- share >= complete
    if (!any(ok)) {
      warning("No year of station ", codes[[i]], " has ", format(100 * complete),
              "% of days with data; the station was dropped.", call. = FALSE)
      next
    }
    runs <- rle(ok)
    ends <- cumsum(runs$lengths)
    best <- which.max(ifelse(runs$values, runs$lengths, 0L))
    chosen <- years[(ends[[best]] - runs$lengths[[best]] + 1L):ends[[best]]]
    d <- d[d$year %in% chosen, , drop = FALSE]
    d$station_code <- codes[[i]]
    selected[[length(selected) + 1L]] <- d
  }

  out <- if (length(selected)) do.call(rbind, selected) else NULL
  if (is.null(out)) {
    out <- data.frame(station_code = character(), date = as.Date(character()), year = integer())
    out[[variable]] <- numeric()
  } else {
    out <- out[order(out$station_code, out$date), , drop = FALSE]
    if (harmonics > 0L) {
      t_day <- as.integer(format(out$date, "%j"))
      for (k in seq_len(harmonics)) {
        out[[paste0("cos", k)]] <- cos(2 * pi * k * t_day / period)
        out[[paste0("sen", k)]] <- sin(2 * pi * k * t_day / period)
      }
    }
    first <- c("station_code", "date", "year", variable, keep)
    out <- out[, c(first, setdiff(names(out), first)), drop = FALSE]
  }
  rownames(out) <- NULL
  attr(out, "completeness") <- do.call(rbind, completeness)
  out
}
