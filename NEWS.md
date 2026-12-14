# eiCompare (development version)

## New features

* New `ei_fastei()` estimates RxC EI with the EM algorithm of the `fastei`
  package (Ubilla Pavez, Hermosilla and Thraves, 2026,
  <doi:10.1007/s11222-026-10946-1>). It estimates all race-candidate pairs at
  once without MCMC, computes standard deviations with a bootstrap over
  precincts, and returns an `eiCompare` object that works with `summary()`,
  `plot()` and `rpv_toDF()`. `fastei` is a suggested package.
* `rpv_normalize()` returns an informative error when passed `ei_fastei()`
  output, which has no district-level samples.

## Bug fixes

* `ei_good()` now fits Goodman's regression as weighted least squares of each
  candidate's share on the group's share, weighted by the precinct totals
  (`lm(cand ~ race, weights = total)`), and its standard error includes the
  covariance of the intercept and slope. Earlier versions put the totals into
  the regression as a second predictor (`glm(cand ~ race + total)`), so the
  reported estimate (intercept plus slope) was the prediction for a precinct
  with no voters. The new `weight_treat` argument selects the specification:
  `"standard"` (the default, the new behavior) or `"covariate"` (the earlier
  behavior, kept so that earlier results can be reproduced). Estimates from
  `ei_good()` change unless `weight_treat = "covariate"` is set.

* `ei_rxc(diagnostic = TRUE)` now seeds each chain (chain `k` uses
  `seed + k`). Previously, with `par_compute = TRUE` the parallel workers
  ignored `seed`, so diagnostic chains differed on every run. Diagnostic
  chains are now reproducible and identical with or without
  `par_compute = TRUE`. Sequential diagnostic chains differ from those of
  earlier versions; `diagnostic = FALSE` results are unchanged.

# eiCompare 3.0.7

## New features

* `ei_iter()` gains a `ci_method` argument for the district-level intervals:
  `"hdi"` (the default and the previous behavior), `"percentile"` (equal-tailed
  quantiles of the `ei` simulations), or `"normal"` (estimate plus or minus
  the normal critical value times the reported standard error).

## CRAN resubmission

* `latlong2fips()` now fails gracefully when the FCC API (geo.fcc.gov) cannot be
  reached: it returns `NA` for that row with an informative message instead of
  an error. It also returns `NA` with a message, rather than an error, when
  `RJSONIO` is not installed.
* Removed the unused `tigris` package from Suggests.
* The parallel back end of `ei_iter()` and `ei_rxc()` (`par_compute = TRUE`)
  now uses `doParallel` instead of the superseded `doSNOW`. Results are
  identical; parallel runs no longer show a progress bar (sequential runs
  still do).
* `ei_iter()` no longer uses the deprecated `purrr::lift()`, so it no longer
  prints a purrr deprecation warning; `purrr` is no longer a dependency.
* Package documentation uses `"_PACKAGE"` in place of the deprecated
  `@docType package`.

## Documentation and tests

* The `ei_iter()` help file explains how each interval is computed from the
  roughly 100 `ei` simulations of the district estimate, and notes that all
  three reflect uncertainty under King's EI model, so they can be narrower
  than the true uncertainty when the data are weakly identified (few precincts
  with a large minority share).
* New tests check that all three interval types contain the point estimate,
  that the normal interval equals the estimate plus or minus the critical value
  times the standard error, and that an invalid `ci_method` is rejected.

# eiCompare 3.0.6

## Bug fixes and improvements

* `ei_good()` now returns an `eiCompare` class object, consistent with `ei_iter()` and `ei_rxc()`. This means `ei_good()` output now works directly with `summary()`, `rpv_toDF()`, and `rpv_plot()`. The function signature is unchanged. The legacy data.frame output is no longer returned by default.
* `rpv_toDF()` now correctly handles column names from `rpv_normalize()` output. Previously, the `ci_95_lower` and `ci_95_upper` columns produced by `rpv_normalize()` were not recognized during column renaming, causing downstream errors in `pivot_longer()`. The function now matches both `ci_lower`/`ci_upper` and `ci_95_lower`/`ci_95_upper` naming conventions.
* `rpv_normalize()` now returns an informative error message when passed `ei_good()` output, explaining that Goodman's regression does not produce the posterior district-level samples required for vote share normalization.
* Switched maintainer to Loren Collingwood (lcollingwood@unm.edu)
* Added RPV analysis vignette demonstrating the full workflow from descriptive analysis through EI estimation and visualization with `eiExpand`

# eiCompare 3.0.5

## added function 11/11/25

* included extract_rxc_precinct() function to extract precinct level estimates from ei_rxc()

# eiCompare 3.0.4

## Package changes
* added rpv_normalize() function
* removed wru dependency
* incorporated rpv_coef_plot() and rpv_toDF() functions from eiExpand package
* edited ei_iter() to have flexible CI parameters (default is 0.95) using bayestestR for calculation and updated column naming, and to use reproducible parallel processing (.inorder=TRUE)
* edited ei_rxc() with repdocuible parallel processing and changed column naming to fit ei_iter()
* Fixed summary.eiCompare() print behavior
* Added viridis to imports for color visualiztion and updated RoxygenNote to 7.3.2

# eiCompare 3.0.3

## Package changes

* fix vignette install error

# eiCompare 3.0.2 

## Package changes

* Removed geocoding helpers from package. These are mostly trivial to code separately and added extra dependencies to the package. Change instigated by update to previous dependency `censusxy`.

# eiCompare 3.0.1

## Minor package changes

* Switched maintainer from Loren Collingwood to Ari Decter-Frain (@aridf)
* Minor changes to functions dependent on `wru` to ensure compatibility with new version

# eiCompare 3.0.0

## General package changes

* Code has been refactored significantly, aligning with modern R packaging (https://r-pkgs.org)
* Roxygen2 now used for documentation (#27, @aridf)
* Update readme, add contributing guide
* Implement Binder instance
* Remove all warnings and notes from `RCMDCHECK()`
* Reduce package dependencies

### New additions:

**Geocoding**:

- Functions for preprocessing addresses.
- Functions for calling Census and Opencage APIs.
- Implemented parallel processing of geocoding API calls.
- Functions for mapping results of geocoding.
- Geocoding vignette/tutorial.

**Bayesian Improved Surname Geocoding (BISG)**

- Functions for manipulating Census geographic area columns.
- Functions for merging Census and precinct data to voter files.
- Wrapper function that cleans and manipulates surnames to maximize the accuracy of BISG.
- BISG vignette/tutorial.

**Ecological Inference (EI)** 

- Functions for preprocessing election data.
- Functions to automate basic descriptive analyses.
- Refactor RxC and Iterative EI functions.
- Summary and plot methods for comparing EI estimates.
- Probability density plots for EI estimates.
- Implemented parallel processing in EI execution.
- Diagnostic plot outputs for Bayesian MCMC estimation of RxC EI.
- Vignettes/tutorials for EI, parallel processing and data vizualizations

**Performance Analysis**

- Performance analysis functions for using data from previous elections to predict turnout for different electoral maps.
- Performance analysis vignette/tutorial.