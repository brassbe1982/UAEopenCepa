## Submission

This is a new submission.

## Test environments

* Windows 11, R 4.6.2, on the maintainer's computer, `R CMD check --as-cran`
* Ubuntu 24.04, R 4.3.3, `R CMD check --as-cran`, and once more without the suggested packages
* GitHub Actions: Windows (R 4.6.2), macOS arm64 (R 4.6.2), Ubuntu (R-devel, 4.6.2 and 4.5.3)
* win-builder: R-devel (2026-12-26 r91163) and R 4.6.2

## R CMD check results

0 errors, 0 warnings, 1 note, on win-builder and on the maintainer's computer: new submission.

* Possibly misspelled words: Aguiar, Ianchovichina and Walmsley are authors. "Computable" is part of the name of the method.
* https://ageconsearch.umn.edu/record/333133 answers automated requests with status 202 (Accepted). It is the stable
  address of the article that describes the GTAP-RD model.

## Notes for the reviewers

* TABLO, GEMPACK, GTAP, GTAP-RD, GDyn and GETAB-D in DESCRIPTION are names of software, data and models.
* One example is in \dontrun{}: `build_dataset()` and its relatives need the GTAP database, which has its own licence and cannot be included.
  `example_dataset()` gives an invented dataset that all other examples, the tests and the vignettes use.
* Files are written only where the user says, and in examples and tests only in `tempdir()`.
* Examples and vignettes use one core, tests at most two.
* No compiled code. No downstream dependencies on CRAN.
