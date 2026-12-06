daily_series <- function(start, end, station = "A001", seed = 1, missing_years = integer()) {
  set.seed(seed)
  date <- seq(as.Date(start), as.Date(end), by = "day")
  d <- data.frame(station_code = station, date = date,
                  precip_mm = round(stats::rexp(length(date), 0.3), 1),
                  temp_max_c = round(stats::rnorm(length(date), 25, 3), 1),
                  stringsAsFactors = FALSE)
  gone <- as.integer(format(date, "%Y")) %in% missing_years
  d$precip_mm[gone & seq_along(date) %% 3 != 0] <- NA
  d
}

test_that("the daily calendar is completed and the harmonics follow margEVT", {
  d <- daily_series("2010-01-01", "2013-12-31")
  d <- d[-c(5, 6, 400), ]                       # days without a row
  d$precip_mm[10] <- NA
  evt <- inmet_evt_data(d, "precip_mm", keep = "temp_max_c")
  expect_equal(nrow(evt), 365 * 4 + 1)         # 2012 is a leap year
  expect_equal(evt$date, seq(as.Date("2010-01-01"), as.Date("2013-12-31"), by = "day"))
  expect_equal(evt$year, as.integer(format(evt$date, "%Y")))
  expect_true(is.na(evt$precip_mm[5]))
  expect_equal(names(evt)[1:5], c("station_code", "date", "year", "precip_mm", "temp_max_c"))
  expect_true(all(c("cos1", "sen1", "cos2", "sen2") %in% names(evt)))

  skip_if_not_installed("margEVT")
  # margEVT is not a declared dependency, so it is not called with `::`
  harmonics <- utils::getFromNamespace("seasonal_harmonics", "margEVT")
  ref <- harmonics(as.integer(format(evt$date, "%j")))
  expect_equal(evt[names(ref)], ref, ignore_attr = TRUE)
})

test_that("only the longest run of complete years is kept", {
  d <- rbind(daily_series("2000-01-01", "2009-12-31", missing_years = 2003),
             daily_series("2000-01-01", "2002-12-31", station = "B002", seed = 2))
  evt <- inmet_evt_data(d, "precip_mm", complete = 0.9)
  a <- evt[evt$station_code == "A001", ]
  expect_equal(range(a$year), c(2004L, 2009L))     # 2004-2009 beats 2000-2002
  expect_equal(range(evt$year[evt$station_code == "B002"]), c(2000L, 2002L))
  comp <- attr(evt, "completeness")
  expect_equal(nrow(comp), 10 + 3)
  expect_lt(comp$complete[comp$station_code == "A001" & comp$year == 2003], 0.9)
  # keeping every year
  all_years <- inmet_evt_data(d, "precip_mm", complete = 0)
  expect_equal(range(all_years$year[all_years$station_code == "A001"]), c(2000L, 2009L))
})

test_that("a year that starts or ends part-way is not complete", {
  d <- daily_series("2003-07-25", "2008-03-31")
  evt <- inmet_evt_data(d, "precip_mm", complete = 0.9)
  expect_equal(range(evt$year), c(2004L, 2007L))
  comp <- attr(evt, "completeness")
  expect_lt(comp$complete[comp$year == 2003], 0.5)
  expect_equal(comp$complete[comp$year == 2004], 1)     # a leap year
  expect_equal(comp$complete[comp$year == 2005], 1)
  # with `complete = 0` the partial years are kept
  expect_equal(range(inmet_evt_data(d, "precip_mm", complete = 0)$year), c(2003L, 2008L))
})

test_that("a station without a complete year is dropped with a warning", {
  d <- daily_series("2000-01-01", "2001-12-31", missing_years = 2000:2001)
  expect_warning(evt <- inmet_evt_data(d, "precip_mm"), "was dropped")
  expect_equal(nrow(evt), 0)
  expect_true(all(c("station_code", "date", "year", "precip_mm") %in% names(evt)))
})

test_that("harmonics, repeated dates and a missing station column are handled", {
  d <- daily_series("2001-01-01", "2002-12-31")
  d <- rbind(d, d[1:3, ])                         # repeated days
  d$station_code <- NULL
  evt <- inmet_evt_data(d, "precip_mm", harmonics = 0)
  expect_equal(nrow(evt), 730)
  expect_false(any(grepl("^(cos|sen)", names(evt))))
  expect_equal(unique(evt$station_code), "")
  three <- inmet_evt_data(d, "precip_mm", harmonics = 3, period = 365)
  expect_true(all(c("cos3", "sen3") %in% names(three)))
  expect_equal(three$cos1[1], cos(2 * pi * 1 / 365))
})

test_that("inmet_evt_data validates its arguments", {
  d <- daily_series("2001-01-01", "2001-12-31")
  expect_error(inmet_evt_data(1), "Date column")
  expect_error(inmet_evt_data(d[, c("station_code", "precip_mm")]), "Date column")
  expect_error(inmet_evt_data(d, "nope"), "one column")
  expect_error(inmet_evt_data(d, c("precip_mm", "temp_max_c")), "one column")
  expect_error(inmet_evt_data(d, keep = "nope"), "not in `x`")
  expect_error(inmet_evt_data(d, harmonics = -1), "positive integer")
  expect_error(inmet_evt_data(d, complete = 2), "complete")
  expect_error(inmet_evt_data(d, period = 0), "period")
})
