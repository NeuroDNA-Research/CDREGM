## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Notes

* "New submission".

* The suggested package 'vdemdata' is not on CRAN. It is only used, behind
  a `requireNamespace()` guard, to fetch V-Dem democracy data in
  `get_country_indicators()`; the bundled `indicators` dataset already
  contains that variable, so the package is fully functional without it.
  It is distributed by the V-Dem Institute on GitHub only
  (https://github.com/vdeminstitute/vdemdata), so no
  `Additional_repositories` field is given.

* Examples that need network access (World Bank and V-Dem APIs), launch
  a Shiny app, or render a report are wrapped in `if (interactive())`.
  Other examples that use optional packages are in `\donttest{}` with
  `requireNamespace()` guards. Tests use `skip_if_offline()` /
  `skip_on_cran()` where they touch the network.

## Test environments

* local: Ubuntu 24.04, R 4.6.2 (`--as-cran --run-donttest`): 0 errors, 0 warnings, 1 note (new submission)
* R-hub and win-builder: pending
