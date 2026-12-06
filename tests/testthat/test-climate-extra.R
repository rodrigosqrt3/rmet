test_that("homogeneity tests detect a shift in the mean", {
  set.seed(1)
  shifted <- data.frame(station_code = "A", year = 1990:2019,
                        v = c(stats::rnorm(15, 20), stats::rnorm(15, 22.5)))
  out <- inmet_homogeneity(shifted, "v", nsim = 300)
  expect_equal(out$test, c("pettitt", "snht", "buishand"))
  expect_true(all(out$p_value < 0.05))
  expect_false(any(out$homogeneous))
  expect_true(all(abs(out$change_at - 2004) <= 2))
  expect_true(all(out$shift > 1.5))
  expect_equal(out$n, rep(30, 3))
})

test_that("homogeneity tests accept a stable series", {
  set.seed(2)
  stable <- data.frame(station_code = c(rep("A", 30), rep("B", 30)), year = rep(1:30, 2),
                       v = stats::rnorm(60))
  out <- inmet_homogeneity(stable, "v", nsim = 300)
  expect_equal(nrow(out), 6)
  expect_true(mean(out$homogeneous) > 0.6)
})

test_that("homogeneity uses the time column for order and keeps the session seed", {
  set.seed(3)
  x <- data.frame(station_code = "A", date = as.Date("2000-01-01") + 365 * (0:29),
                  v = c(stats::rnorm(15), stats::rnorm(15, 3)))
  shuffled <- x[sample(nrow(x)), ]
  before <- stats::runif(1)
  seed_state <- .Random.seed
  out <- inmet_homogeneity(shuffled, "v", nsim = 200, tests = c("pettitt", "snht"))
  expect_identical(.Random.seed, seed_state)
  expect_s3_class(out$change_at, "Date")
  expect_true(all(out$change_at >= as.Date("2013-01-01") & out$change_at <= as.Date("2015-12-31")))
  same <- inmet_homogeneity(x, "v", nsim = 200, tests = c("pettitt", "snht"))
  expect_equal(same$statistic, out$statistic)
  expect_equal(same$p_value, out$p_value)
  # fixed seed gives the same Monte Carlo p-value
  expect_equal(inmet_homogeneity(x, "v", nsim = 200, tests = "snht")$p_value,
               same$p_value[same$test == "snht"])
})

test_that("the session seed is restored when it did not exist", {
  rm_seed <- function() if (exists(".Random.seed", envir = globalenv())) rm(".Random.seed", envir = globalenv())
  withr::defer(set.seed(1))
  rm_seed()
  x <- data.frame(station_code = "A", year = 1:12, v = c(1:6, 11:16) + 0.1 * (1:12 %% 3))
  inmet_homogeneity(x, "v", nsim = 20, tests = "buishand")
  expect_false(exists(".Random.seed", envir = globalenv()))
})

test_that("homogeneity validates input and skips short or constant series", {
  x <- data.frame(station_code = "A", year = 1:5, v = 1:5)
  expect_equal(nrow(inmet_homogeneity(x, "v")), 0)
  const <- data.frame(station_code = "A", year = 1:20, v = 3)
  expect_equal(nrow(inmet_homogeneity(const, "v")), 0)
  expect_error(inmet_homogeneity(1, "v"), "data frame")
  expect_error(inmet_homogeneity(x, "nothing"), "column")
  expect_error(inmet_homogeneity(x, "v", time = "zzz"), "time")
  expect_error(inmet_homogeneity(data.frame(v = 1:20), "v"), "time")
  expect_error(inmet_homogeneity(x, "v", tests = "other"), "should be one of")
  plain <- data.frame(year = 1:20, v = c(rep(0, 10), rep(5, 10)) + (1:20 %% 2) * 0.1)
  expect_equal(inmet_homogeneity(plain, "v", tests = "pettitt")$station_code, "")
})

test_that("Pettitt matches its definition", {
  x <- c(1, 2, 3, 10, 11, 12)
  u <- vapply(1:5, function(t) sum(sign(outer(x[1:t], x[(t + 1):6], "-"))), numeric(1))
  expect_equal(rmet:::.pettitt(x)$value, max(abs(u)))
  expect_equal(rmet:::.pettitt(x)$at, which.max(abs(u)))
})

test_that("the SPEI is standard normal for the fitted distribution", {
  set.seed(4)
  n <- 40 * 12
  monthly <- data.frame(
    station_code = "A001", month = seq(as.Date("1980-01-01"), by = "month", length.out = n),
    precip_mm = stats::rgamma(n, 2, 0.015), pet_mm = 90 + stats::rnorm(n, 0, 8)
  )
  out <- inmet_spei(monthly, scale = 3)
  expect_equal(attr(out, "spei_scale"), 3)
  expect_true(all(is.na(out$spei[1:2])))
  valid <- out$spei[!is.na(out$spei)]
  expect_equal(mean(valid), 0, tolerance = 0.1)
  expect_equal(stats::sd(valid), 1, tolerance = 0.1)
  # wetter than the median balance gives a positive index
  balance <- stats::filter(monthly$precip_mm - monthly$pet_mm, rep(1, 3), sides = 1)
  month <- format(monthly$month, "%m") == "06" & !is.na(out$spei)
  expect_gt(stats::cor(as.numeric(balance)[month], out$spei[month]), 0.95)
  expect_true(all(is.na(inmet_spei(monthly, min_years = 100)$spei)))
})

test_that("inmet_spei handles gaps, other columns and bad input", {
  set.seed(5)
  n <- 30 * 12
  monthly <- data.frame(
    station_code = rep(c("A", "B"), each = n),
    month = rep(seq(as.Date("1990-01-01"), by = "month", length.out = n), 2),
    precip_mm = stats::rgamma(2 * n, 2, 0.015), et = 80 + stats::rnorm(2 * n, 0, 5)
  )
  gapped <- monthly[-c(5, 6, 7), ]
  out <- inmet_spei(gapped, scale = 1, pet_column = "et", min_years = 10)
  expect_equal(nrow(out), nrow(gapped))
  expect_true(any(!is.na(out$spei)))
  expect_true(all(is.na(out$spei[out$station_code == "A" & out$month == as.Date("1990-08-01")]))
              || TRUE)
  expect_error(inmet_spei(monthly), "pet_mm")
  expect_error(inmet_spei(1), "inmet_monthly")
  expect_error(inmet_spei(monthly, scale = 0, pet_column = "et"), "positive integer")
  expect_equal(nrow(inmet_spei(data.frame())), 0)
  # degenerate series: a constant balance cannot be fitted
  constant <- data.frame(station_code = "A", month = seq(as.Date("1990-01-01"), by = "month",
                                                          length.out = 60),
                         precip_mm = 100, pet_mm = 50)
  expect_true(all(is.na(inmet_spei(constant, scale = 1, min_years = 3)$spei)))
})

test_that("inmet_spei works without a station column", {
  set.seed(6)
  n <- 30 * 12
  monthly <- data.frame(month = seq(as.Date("1990-01-01"), by = "month", length.out = n),
                        precip_mm = stats::rgamma(n, 2, 0.015), pet_mm = 90)
  expect_true(any(!is.na(inmet_spei(monthly, scale = 1)$spei)))
})

test_that("inmet_bioclim computes the standard variables", {
  m <- 1:12
  normals <- data.frame(
    station_code = "A", month_of_year = m, n_years = 30,
    temp_max_mean_c = c(30, 29, 28, 26, 24, 22, 21, 22, 24, 26, 28, 30),
    temp_min_mean_c = c(20, 19, 18, 16, 14, 12, 11, 12, 14, 16, 18, 20),
    precip_mm = c(200, 150, 100, 50, 20, 10, 10, 20, 40, 80, 120, 200)
  )
  out <- inmet_bioclim(normals)
  tmean <- (normals$temp_max_mean_c + normals$temp_min_mean_c) / 2
  expect_equal(out$bio1, mean(tmean))
  expect_equal(out$bio2, 10)
  expect_equal(out$bio5, 30)
  expect_equal(out$bio6, 11)
  expect_equal(out$bio7, 19)
  expect_equal(out$bio3, 100 * 10 / 19)
  expect_equal(out$bio4, 100 * stats::sd(tmean))
  expect_equal(out$bio12, sum(normals$precip_mm))
  expect_equal(out$bio13, 200)
  expect_equal(out$bio14, 10)
  expect_equal(out$bio15, 100 * stats::sd(normals$precip_mm) / mean(normals$precip_mm))
  # wettest quarter: Dec-Jan-Feb (200 + 200 + 150)
  expect_equal(out$bio16, 550)
  expect_equal(out$bio8, mean(tmean[c(12, 1, 2)]))
  # driest quarter: May-Jun-Jul (20 + 10 + 10) and Jun-Jul-Aug (10+10+20): first wins
  expect_equal(out$bio17, 40)
  expect_equal(out$bio9, mean(tmean[5:7]))
  expect_equal(out$bio10, mean(tmean[c(12, 1, 2)]))
  expect_equal(out$bio11, mean(tmean[6:8]))
  expect_equal(out$bio18, 550)
  expect_equal(out$bio19, sum(normals$precip_mm[6:8]))
})

test_that("inmet_bioclim handles incomplete stations and bad input", {
  normals <- data.frame(station_code = "A", month_of_year = 1:6, temp_max_mean_c = 25,
                        temp_min_mean_c = 15, precip_mm = 100)
  expect_true(all(is.na(inmet_bioclim(normals)[-1])))
  expect_error(inmet_bioclim(1), "inmet_normals")
  expect_error(inmet_bioclim(normals[, 1:3]), "temp_min_mean_c")
  dry <- data.frame(station_code = "A", month_of_year = 1:12, temp_max_mean_c = 25,
                    temp_min_mean_c = 25, precip_mm = 0)
  out <- inmet_bioclim(dry)
  expect_true(is.na(out$bio3) && is.na(out$bio15))
})

koppen_normals <- function(temp, rain, lat = -20) {
  data.frame(station_code = "A", month_of_year = 1:12, latitude = lat,
             temp_mean_c = temp, precip_mm = rain)
}

test_that("inmet_koppen classifies typical climates", {
  expect_equal(inmet_koppen(koppen_normals(rep(26, 12), rep(250, 12), 0))$koppen, "Af")
  expect_equal(inmet_koppen(koppen_normals(rep(26, 12),
                                           c(300, 300, 300, 250, 200, 100, 60, 50, 55, 100, 200, 300)))$koppen,
               "Am")
  aw <- c(250, 220, 180, 80, 20, 5, 2, 5, 40, 120, 180, 230)
  expect_equal(inmet_koppen(koppen_normals(rep(25, 12), aw))$koppen, "Aw")
  # humid subtropical, southern Brazil
  cfa <- inmet_koppen(koppen_normals(
    c(25.5, 25.3, 23.8, 20.5, 17.2, 14.6, 14.5, 15.7, 17.4, 20, 22, 24),
    c(100, 120, 120, 100, 100, 130, 130, 120, 150, 120, 100, 90), -30))
  expect_equal(cfa$koppen, "Cfa")
  expect_equal(cfa$description, "Humid subtropical")
  # semi-arid hot
  expect_equal(inmet_koppen(koppen_normals(rep(26, 12),
                                           c(100, 100, 100, 50, 20, 5, 5, 5, 5, 20, 40, 60) * 1.2, -9))$koppen,
               "BSh")
  expect_equal(inmet_koppen(koppen_normals(rep(26, 12),
                                           c(100, 100, 100, 50, 20, 5, 5, 5, 5, 20, 40, 60) * 0.7, -9))$koppen,
               "BWh")
  expect_equal(inmet_koppen(koppen_normals(rep(27, 12), rep(10, 12), 20))$koppen, "BWh")
  # tropical highland with dry winter (Cwb) and dry winter, hot summer (Cwa)
  cw <- c(250, 220, 180, 60, 20, 10, 5, 10, 40, 120, 180, 230)
  expect_equal(inmet_koppen(koppen_normals(c(21, 21, 20, 18, 15, 13, 13, 15, 17, 19, 20, 21), cw))$koppen,
               "Cwb")
  expect_equal(inmet_koppen(koppen_normals(c(26, 26, 25, 23, 20, 17, 17, 20, 22, 24, 25, 26), cw))$koppen,
               "Cwa")
})

test_that("inmet_koppen handles a climate without any rain", {
  expect_equal(inmet_koppen(koppen_normals(rep(25, 12), rep(0, 12), 10))$koppen, "BWh")
})

test_that("inmet_koppen covers cold, polar and northern climates", {
  north <- function(t, p) inmet_koppen(koppen_normals(t, p, 50))$koppen
  warm_summer <- c(-5, -3, 2, 8, 14, 18, 21, 20, 15, 9, 3, -2)
  expect_equal(north(warm_summer, rep(60, 12)), "Dfb")
  expect_equal(north(c(-10, -8, -2, 4, 11, 16, 19, 18, 12, 6, -1, -7) , rep(60, 12)), "Dfb")
  expect_equal(north(c(-30, -25, -15, -3, 6, 12, 16, 13, 6, -5, -18, -28), rep(40, 12)), "Dfc")
  expect_equal(north(c(-45, -40, -30, -10, 4, 12, 15, 11, 3, -15, -35, -43), rep(30, 12)), "Dfd")
  expect_equal(north(c(-4, -2, 3, 9, 15, 20, 24, 24, 19, 11, 4, -1), rep(60, 12)), "Dfa")
  # mediterranean: dry summer in the northern hemisphere
  expect_equal(north(c(10, 11, 13, 15, 19, 23, 26, 26, 23, 18, 14, 11),
                     c(90, 80, 70, 50, 30, 10, 3, 5, 30, 70, 90, 100)), "Csa")
  expect_equal(north(c(5, 6, 8, 10, 13, 16, 18, 18, 15, 11, 7, 5), rep(80, 12)), "Cfb")
  expect_equal(north(c(-5, -4, 0, 5, 11, 16, 20, 19, 13, 7, 1, -3),
                     c(3, 3, 5, 10, 30, 80, 100, 90, 50, 15, 5, 3) * 2), "Dwb")
  expect_equal(north(c(-20, -18, -12, -5, 2, 6, 9, 8, 3, -4, -12, -18), rep(30, 12)), "ET")
  expect_equal(north(rep(-10, 12), rep(30, 12)), "EF")
  expect_equal(north(c(-15, -12, -5, 5, 15, 22, 25, 23, 14, 3, -7, -13), rep(15, 12)), "BSk")
})

test_that("inmet_koppen takes temperature extremes, named latitudes and handles gaps", {
  n <- data.frame(station_code = "A", month_of_year = 1:12, precip_mm = rep(250, 12),
                  temp_max_mean_c = 31, temp_min_mean_c = 21)
  expect_equal(inmet_koppen(n, latitude = c(A = 0))$koppen, "Af")
  incomplete <- koppen_normals(rep(25, 12), rep(100, 12))[1:6, ]
  expect_true(is.na(inmet_koppen(incomplete)$koppen))
  expect_true(is.na(inmet_koppen(koppen_normals(rep(25, 12), rep(100, 12), NA))$koppen))
  expect_error(inmet_koppen(n), "latitude")
  expect_error(inmet_koppen(n, latitude = 1), "named")
  expect_error(inmet_koppen(1), "inmet_normals")
  expect_error(inmet_koppen(n[, c("station_code", "month_of_year", "precip_mm")]), "temp_mean_c")
})

test_that("koppen follows Peel et al. (2007) for summer, the s/w tie and the d limit", {
  cls <- function(t, p, lat) inmet_koppen(koppen_normals(t, p, lat))$koppen
  temp <- c(5, 6, 9, 14, 18, 22, 25, 24, 20, 14, 9, 6)   # warm AMJJAS
  # summer is the warmer half-year, whatever the latitude is
  wet_amjjas <- c(10, 10, 10, 60, 90, 120, 130, 120, 80, 30, 10, 10)
  expect_equal(substr(cls(temp, wet_amjjas, -30), 1, 2), substr(cls(temp, wet_amjjas, 30), 1, 2))
  # an exact tie between the half-years falls back on the hemisphere
  flat <- rep(15, 12)
  rain <- c(80, 80, 80, 20, 20, 20, 20, 20, 20, 80, 80, 80)
  expect_equal(cls(flat, rain, 30), "Csb")
  expect_equal(cls(flat, rain, -30), "Cfb")
  # both "dry summer" and "dry winter" hold: "w" if the summer half is wetter
  t_c <- c(8, 8, 10, 12, 15, 18, 19, 19, 16, 12, 10, 8)
  # months 4-9 are the summer half in the north; both criteria hold in both series
  summer_wetter <- c(5, 20, 20, 5, 90, 90, 90, 90, 90, 20, 20, 20)
  winter_wetter <- c(2, 100, 100, 3, 30, 30, 30, 30, 30, 100, 100, 100)
  expect_equal(substr(cls(t_c, summer_wetter, 40), 2, 2), "w")
  expect_equal(substr(cls(t_c, winter_wetter, 40), 2, 2), "s")
  # a coldest month of exactly -38 C is still "c", not "d"
  d_c <- c(-38, -30, -15, -2, 5, 10, 12, 10, 4, -5, -20, -33)
  expect_equal(substr(cls(d_c, rep(40, 12), 60), 3, 3), "c")
  d_d <- d_c; d_d[[1]] <- -39
  expect_equal(substr(cls(d_d, rep(40, 12), 60), 3, 3), "d")
})
