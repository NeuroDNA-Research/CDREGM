## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Notes

* "New submission".

* The package makes no network requests; all functions work on the
  bundled datasets.

* Examples that launch a Shiny app or render a report are wrapped in
  `if (interactive())`. Other examples that use optional packages are in
  `\donttest{}` with `requireNamespace()` guards.

## Test environments

* local: Ubuntu 24.04, R 4.6.2, all Suggests installed (`--as-cran --run-donttest`): 0 errors, 0 warnings, 1 note (new submission)
* win-builder: R-devel and R-oldrelease (pending)
* R-hub: linux (R-devel), windows, macos-arm64, nosuggests (pending)
