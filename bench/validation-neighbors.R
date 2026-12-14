# Validation of inmet_fill_neighbors() and inmet_qc_spatial() with real data.
#
#   Rscript bench/validation-neighbors.R 2023 RS
#
# 1. Hides 3000 random known hourly temperatures of the stations of one state,
#    fills them from the neighbouring stations and reports the error.
# 2. Runs the spatial quality control on the untouched data and compares the
#    flagged values with those flagged by the single-station inmet_qc().
#
# Reference (year 2023, state RS, 45 stations, 373,572 hours):
#   fill: 2991 of 3000 recovered, RMSE 1.34 degC, MAE 0.99, bias -0.02,
#         95% of the errors below 2.6 degC, in 1.2 s
#   spatial QC: 41 of 337,606 temperatures flagged (0.012%), none of them
#         also flagged by inmet_qc(); pressure: 76 of 355,283 (0.021%)

args <- commandArgs(trailingOnly = TRUE)
year <- if (length(args) >= 1L) as.integer(args[[1]]) else 2023L
state <- if (length(args) >= 2L) args[[2]] else "RS"

if (requireNamespace("pkgload", quietly = TRUE) && file.exists("DESCRIPTION")) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  library(rmet)
}

x <- as.data.frame(inmet_get(year, quiet = TRUE))
x <- x[x$state == state, c("station_code", "latitude", "longitude", "datetime",
                           "temp_dry_c", "pressure_station_hpa")]
cat("stations:", length(unique(x$station_code)), " rows:", nrow(x), "\n")

set.seed(10)
truth <- x$temp_dry_c
hidden <- sample(which(!is.na(truth)), 3000)
masked <- x
masked$temp_dry_c[hidden] <- NA
elapsed <- system.time(filled <- inmet_fill_neighbors(masked, "temp_dry_c"))[["elapsed"]]
recovered <- hidden[!is.na(filled$temp_dry_c[hidden])]
error <- filled$temp_dry_c[recovered] - truth[recovered]
cat(sprintf("fill: %d of %d recovered, RMSE %.2f, MAE %.2f, bias %.2f, 95%% |error| < %.2f, %.1f s\n",
            length(recovered), length(hidden), sqrt(mean(error^2)), mean(abs(error)),
            mean(error), quantile(abs(error), 0.95), elapsed))

checked <- inmet_qc_spatial(x, c("temp_dry_c", "pressure_station_hpa"))
print(attr(checked, "spatial_summary"))
single <- inmet_qc(x[, c("station_code", "datetime", "temp_dry_c")], quiet = TRUE)
spatial <- !is.na(checked$temp_dry_c_flag)
cat("flagged by the spatial check:", sum(spatial), "; also flagged by inmet_qc():",
    sum(!is.na(single$temp_dry_c_flag[spatial])), "\n")
