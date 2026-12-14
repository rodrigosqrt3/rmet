## Submission

This is an update from 0.4.0 to 0.5.0. It adds:

* extreme value analysis (`inmet_annual_maxima()`, `inmet_gev_fit()`,
  `inmet_return_levels()`, `inmet_idf()`, `inmet_pot()`, `inmet_gpd_fit()`,
  `inmet_pot_return_levels()`, `inmet_gpd_stability()`), checked against evd,
  extRemes, ismev, lmom and POT;
* gap filling and checks from neighbouring stations
  (`inmet_fill_neighbors()`, `inmet_qc_spatial()`), `inmet_homogeneity()`,
  `inmet_spei()`, `inmet_bioclim()` and `inmet_koppen()`;
* a parsed-data cache that makes re-reading a year several times faster, and
  Parquet export (`inmet_export_parquet()`, `inmet_read_parquet()`);
* kriging in `inmet_interpolate()`, and the official INMET normals and the
  design evapotranspiration maps (`inmet_official_normals()`,
  `inmet_et0_grid()`, `inmet_et0_at()`).

The new Suggests are nanoparquet, readxl, terra and openxlsx (tests only). All
are optional: the functions that use them stop with an installation message
when they are missing, and their tests are skipped. There are no new Imports.
Details are in NEWS.md.

## Test environments

* local Windows 11, R 4.6.2 (with Rtools 4.5 and pandoc)
* GitHub Actions (R-CMD-check on Linux, macOS and Windows)
* win-builder (to be run before submission)

## R CMD check results

Run locally with `--as-cran` and the vignettes built: 0 errors | 0 warnings | 1 note.

* `checking CRAN incoming feasibility ... NOTE`: maintainer line, and the INMET
  URLs could not be checked because the server resets automated connections
  from the check machine. To be repeated on win-builder
  before submission.

## Notes

* Network access is only used by functions that download data; all examples
  that download are wrapped in `\donttest{}` or `\dontrun{}` and write to
  `tempdir()`. Tests mock all network calls (live tests run only with
  `RMET_RUN_NETWORK_TESTS=true`).
* The default cache directory is `tools::R_user_dir("rmet", "cache")`, unless
  the user sets the option `rmet.cache_dir` or `RMET_CACHE_DIR`.
* Test coverage is 100 % (R and C code).

## Reverse dependencies

There are no reverse dependencies.
