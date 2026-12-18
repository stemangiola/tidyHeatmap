## Submission

This is a patch release (1.13.4) of tidyHeatmap. It removes all use of `purrr::when()`,
which is defunct in purrr 1.3.0 and makes the current CRAN version (1.13.1) fail.

## R CMD check results

0 errors | 0 warnings | 1 note

* Checked with `R CMD check --as-cran` on macOS (aarch64-apple-darwin23),
  R 4.6.1, with purrr 1.3.0.
* NOTE: "Skipping checking HTML validation: 'tidy' doesn't look like recent
  enough HTML Tidy." This comes from the local check machine, not the package.
