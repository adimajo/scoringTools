# scoringTools 0.1.4

* Resubmission after archival on CRAN (2024-04-01) due to a test failure on one platform.
* `speedglm` fits on (nearly) collinear design matrices now fall back on `glm()` instead of failing with a singular matrix error, which made `topdown_iter()` tests fail intermittently.
* Tests: replaced the defunct `testthat::with_mock()` by `testthat::with_mocked_bindings()`.
* `print()` for `discretization` objects is now a registered S3 method with a standard `(x, ...)` signature.
* Class checks in input validation now use `methods::is()` instead of comparing `class()` results.
* Fixed `inst/CITATION` (package name and `person()` use) and an arXiv reference in DESCRIPTION (now a DOI).
* Dropped `renv` and Travis CI; CI now relies on the standard `r-lib/actions` workflows (R-CMD-check on Linux, macOS and Windows, and test coverage).

# scoringTools 0.1.2

* Bug fix in "best" discretization selection (when several parameter-candidates are provided)
* Greater modularity in the code which will make further improvements easire
* The shiny app is (mostly) working
* Bug fix from the new way order() behaves in r-devel (see https://github.com/Rdatatable/data.table/issues/4838)

# scoringTools 0.1.1

* Minor bugs, e.g. cannot use plotly figures on some CRAN check servers

# scoringTools 0.1.0

* Improved code quality through tests, CI, grouping of common operations into custom functions
* Follows re-release of glmdisc and glmtree on CRAN
* Follows coming-up submission of research paper on reject inference
