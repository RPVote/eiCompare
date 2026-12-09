## Resubmission of an archived package

eiCompare was archived on 2024-03-02 for a policy violation ("On Internet
access"). Version 3.0.4 failed its tests and vignettes when the `wru`
package's interface changed and when remote census resources could not be
reached. This version addresses that:

* The `wru` dependency and all functions, tests, and vignette code that called
  it (and downloaded census data through it) have been removed. No test,
  example, or vignette accesses the internet.
* The one remaining function that uses an online resource, `latlong2fips()`
  (FCC geocoding API), now fails gracefully with an informative message and an
  `NA` result if the resource is unavailable, as required by the CRAN policy.

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission / package was archived on CRAN (explained above).
* Possibly misspelled words in DESCRIPTION: "Imai" is an author surname and
  "et al." is the standard citation abbreviation.

The superseded `doSNOW` dependency has been replaced with `doParallel`.

## Test environments

* local macOS (aarch64-apple-darwin), R 4.4.2: 0 errors | 0 warnings | 1 note
* win-builder, R-devel (2026-12-09 r91045 ucrt): 0 errors | 0 warnings | 1 note

## Reverse dependencies

None (the package is not currently on CRAN).
