# Cross-validation of the extreme value functions of rmet against independent
# implementations: evd (fgev, fpot), ismev, extRemes, lmom and POT.
# Needs these packages; nothing is downloaded.
#
#   Rscript bench/validation-evt.R

suppressMessages(pkgload::load_all(".", quiet = TRUE))
need <- c("evd", "extRemes", "lmom", "POT", "ismev")
miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) stop("Install: ", paste(miss, collapse = ", "))

cmp <- function(label, a, b, tol) {
  d <- max(abs(a - b))
  cat(sprintf("%-58s max|diff| = %-9.3g %s\n", label, d, if (d <= tol) "OK" else "<<< CHECK"))
  invisible(d <= tol)
}
ok <- TRUE

cat("== GEV, maximum likelihood (n = 50, 200, 2000) ==\n")
for (n in c(50, 200, 2000)) {
  set.seed(n)
  x <- rmet_rgev(n, loc = 60, scale = 15, shape = 0.12)
  mine <- inmet_gev_fit(x, "ml")
  ref <- evd::fgev(x, std.err = TRUE)
  ok <- cmp(sprintf("parameters, n = %d (evd::fgev)", n), mine$par, ref$estimate, 5e-3) && ok
  ok <- cmp(sprintf("nll, n = %d", n), mine$nll, ref$deviance / 2, 1e-4) && ok
  ok <- cmp(sprintf("standard errors, n = %d", n), sqrt(diag(mine$vcov)), ref$std.err, 5e-3 * max(ref$std.err)) && ok
  fe <- extRemes::fevd(x, type = "GEV", method = "MLE")
  cat(sprintf("   extRemes::fevd nll %.6f | rmet nll %.6f\n", fe$results$value, mine$nll))
}

cat("\n== GEV, L-moments (lmom::pelgev; k = -shape) ==\n")
set.seed(7)
x <- rmet_rgev(300, 60, 15, 0.1)
p <- lmom::pelgev(lmom::samlmu(x))
mine <- inmet_gev_fit(x, "lmom")
ok <- cmp("loc, scale, shape", mine$par, c(p[[1]], p[[2]], -p[[3]]), 1e-4) && ok

cat("\n== Return levels and intervals (n = 80) ==\n")
set.seed(11)
x <- rmet_rgev(80, 60, 15, 0.1)
fit <- inmet_gev_fit(x, "ml")
rl <- inmet_return_level(fit, c(10, 50, 100), ci = "delta")
fe <- extRemes::fevd(x, type = "GEV", method = "MLE")
er <- extRemes::return.level(fe, c(10, 50, 100))
ok <- cmp("levels vs extRemes::return.level", rl$level, as.numeric(er), 1e-3) && ok
eci <- extRemes:::ci.fevd(fe, method = "normal", return.period = c(10, 50, 100), alpha = 0.05)
ok <- cmp("delta-method bounds vs extRemes::ci (normal)", c(rl$lower, rl$upper),
          c(eci[, 1], eci[, 3]), 0.02) && ok
rlp <- inmet_return_level(fit, 100, ci = "profile")
# independent check of the profile interval: at each bound the profiled
# log-likelihood must be qchisq(0.95, 1) / 2 below its maximum. The level z of
# the 100-year return period replaces the location; the rest is re-optimised
# with evd::dgev.
profile_nll <- function(z) {
  k <- -log(1 - 1 / 100)
  obj <- function(p) {
    sigma <- exp(p[[1]]); xi <- p[[2]]
    mu <- z - sigma / xi * (k^(-xi) - 1)
    -sum(evd::dgev(x, loc = mu, scale = sigma, shape = xi, log = TRUE))
  }
  best <- Inf
  for (s in list(c(log(15), 0.1), c(log(10), 0.3), c(log(20), -0.1))) {
    o <- suppressWarnings(stats::optim(s, obj, method = "Nelder-Mead", control = list(reltol = 1e-12, maxit = 5000)))
    best <- min(best, o$value)
  }
  best
}
nll_hat <- -sum(evd::dgev(x, fit$par[["loc"]], fit$par[["scale"]], fit$par[["shape"]], log = TRUE))
drop <- vapply(c(rlp$lower, rlp$upper), function(z) profile_nll(z) - nll_hat, 0)
cat(sprintf("   profile 100-yr: rmet [%.2f, %.2f] | deviance/2 at the bounds: %.4f and %.4f (target %.4f)\n",
            rlp$lower, rlp$upper, drop[[1]], drop[[2]], stats::qchisq(0.95, 1) / 2))
ok <- cmp("profile bounds: profiled log-likelihood drop", drop, rep(stats::qchisq(0.95, 1) / 2, 2), 0.02) && ok
cat("\n== Gumbel (shape fixed at 0) ==\n")
set.seed(3)
x <- rmet_rgev(120, 40, 8, 0)
mine <- inmet_gev_fit(x, "ml", dist = "gumbel")
ref <- evd::fgev(x, shape = 0)
ok <- cmp("loc, scale vs evd::fgev(shape = 0)", mine$par[1:2], ref$estimate, 5e-3) && ok

cat("\n== Generalized Pareto, maximum likelihood ==\n")
for (n in c(100, 1000)) {
  set.seed(100 + n)
  y <- evd::rgpd(n, loc = 0, scale = 8, shape = 0.15)
  mine <- inmet_gpd_fit(y)
  ref <- evd::fpot(y, threshold = 0, model = "gpd", std.err = TRUE)
  ok <- cmp(sprintf("scale, shape n = %d (evd::fpot)", n), mine$par, ref$estimate, 5e-3) && ok
  ok <- cmp(sprintf("standard errors n = %d", n), sqrt(diag(mine$vcov)), ref$std.err, 5e-3 * max(ref$std.err)) && ok
  pp <- POT::fitgpd(y, threshold = 0, est = "mle")
  ok <- cmp(sprintf("scale, shape n = %d (POT::fitgpd)", n), mine$par, as.numeric(pp$param), 5e-3) && ok
}

cat("\n== Simulation: true parameters and coverage of the 100-year level ==\n")
truth <- c(loc = 60, scale = 15, shape = 0.1)
q100 <- truth[["loc"]] + truth[["scale"]] / truth[["shape"]] * ((-log(1 - 1 / 100))^(-truth[["shape"]]) - 1)
hit <- c(delta = 0, profile = 0); err <- numeric(); R <- 300
for (r in seq_len(R)) {
  set.seed(1000 + r)
  fit <- inmet_gev_fit(rmet_rgev(60, truth[["loc"]], truth[["scale"]], truth[["shape"]]), "ml")
  d <- inmet_return_level(fit, 100, ci = "delta"); p <- inmet_return_level(fit, 100, ci = "profile")
  hit[["delta"]] <- hit[["delta"]] + (d$lower <= q100 && q100 <= d$upper)
  hit[["profile"]] <- hit[["profile"]] + (!is.na(p$lower) && p$lower <= q100 && q100 <= p$upper)
  err <- c(err, d$level - q100)
}
cat(sprintf("true 100-yr level %.1f | mean estimate %+.1f | coverage delta %.0f%% profile %.0f%% (nominal 95%%)\n",
            q100, mean(err), 100 * hit[["delta"]] / R, 100 * hit[["profile"]] / R))
cat(if (ok) "\nALL CROSS-CHECKS PASSED\n" else "\nSOME CHECKS NEED ATTENTION\n")
