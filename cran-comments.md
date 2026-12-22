## R CMD check results

0 errors | 0 warnings | 2 notes

Checked on macOS (aarch64), R 4.4.3, with --as-cran --no-manual.
Examples, tests and vignette builds passed.

* checking installed package size ... NOTE
  Installed size is 5.3 MB; subdirectories `data` (2.9 MB) and `help`
  (1.6 MB) exceed 1 MB. The package includes two xz-compressed CASEN
  example datasets with realistic complex-survey structure and official
  labels.

* checking for future file timestamps ... NOTE
  Unable to verify current time in the checking environment.

## Changes

* Version 0.3.7 corrects within-survey significance tests to account for
  covariance, negative-estimate CVs, complete-case counts and binary validation.
* Results remain data frames. New obs_tests() and obs_export() functions make
  tests and reporting available independently of Excel generation.
* Within-survey quantile contrasts return NA with a warning until joint
  covariance is supported. Comparisons across designs assume independence.
* Regression tests cover survey contrasts, missing values and exporting
  serialized results without the original survey design.

## Downstream dependencies

There are currently no downstream dependencies for this package on CRAN.
