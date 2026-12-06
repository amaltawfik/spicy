## Test environments

* Local: Windows 11, R 4.6.2 (with and without the suggested packages)
* GitHub Actions: Windows (R-release), macOS (R-release), Ubuntu
  (R-release, R-devel, R-oldrel-1)

## R CMD check results

0 errors | 0 warnings | 1 NOTE

The NOTE is from the incoming-feasibility check: "Found the following
(possibly) invalid ROR IDs: 04j47fz63". The identifier is the
maintainer's and is valid: ror.org answers 429 to automated requests,
as it did to the URL check of 0.14.0 and 0.14.1.

## Reverse dependencies

None.

## Notes on this submission

This release adds five table functions and changes the default of some
statistics in the regression tables; NEWS.md lists each change. As for
0.14.0 and 0.14.1, CRAN runs a reduced set of tests, and the full suite
runs on GitHub Actions.
