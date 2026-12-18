## Resubmission

This is a resubmission of a package archived on 2024-04-01 because a test
failed on r-devel-linux-x86_64-fedora-clang (`speedglm` "system is
computationally singular" in `test-topdown.R`) and was not corrected in time.

Changes since 0.1.3:

* `speedglm` fits now fall back on `glm()` when they fail numerically on
  (nearly) collinear design matrices. I could not reproduce the original
  failure locally (the same test passed on 40 random seeds before and after
  the change, on Linux with R 4.6.2), so this is a defensive fix
  rather than a confirmed root-cause fix.
* Tests no longer use `testthat::with_mock()` (defunct in recent testthat).
* S3 `print` method registered and given a standard `(x, ...)` signature;
  `class()` comparisons replaced by `methods::is()`.
* `inst/CITATION` fixed; arXiv reference in DESCRIPTION replaced by its DOI.

## Test environments

* Pop!_OS 24.04 (Ubuntu noble), R 4.6.2, `R CMD check --as-cran`
* GitHub Actions: see `.github/workflows/R-CMD-check.yaml`
  (macOS, Windows, Ubuntu release / devel / oldrel-1)

## R CMD check results

0 errors | 0 warnings | 2 notes

* "CRAN incoming feasibility": New submission / package was archived on CRAN
  (see Resubmission above).
* "Skipping checking math rendering: package 'V8' unavailable" is specific to
  my local environment.
