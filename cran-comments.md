## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Notes

* "New submission".

* Possibly misspelled words in DESCRIPTION (Ridley, Llaugel, CDR): these
  are author surnames of the cited papers and the model's acronym
  (Capitalism, Democracy and Rule of Law), defined in the Description.

* The package makes no network requests; all functions work on the
  bundled datasets.

* Examples that launch a Shiny app or render a report are wrapped in
  `if (interactive())`. Other examples that use optional packages are in
  `\donttest{}` with `requireNamespace()` guards.

## Test environments

* local: Ubuntu 24.04, R 4.6.2, all Suggests installed (`--as-cran --run-donttest`): 0 errors, 0 warnings, 1 note (new submission)
* local, no Suggests installed (`_R_CHECK_FORCE_SUGGESTS_=false`, testthat only): Status OK
* win-builder: R-release (R 4.6.2): 1 NOTE (new submission, spelling as above)
* win-builder: R-oldrelease (R 4.5.3): 1 NOTE (new submission, spelling as above)
* win-builder: R-devel (2026-12-15 r91103): 1 NOTE (new submission, spelling as above)
* R-hub: linux (R-devel), windows (R-devel), macos-arm64 (R-devel): Status OK
  (the R-hub nosuggests container failed while installing third-party
  dependencies, before checking this package; see the local no-Suggests run above)
