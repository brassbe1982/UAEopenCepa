## Submission

This is a new submission.

## Test environments

* Ubuntu 24.04, R 4.3.3, `R CMD check --as-cran` on the submitted tarball
* [to do] Windows 11, R 4.6.2, on the maintainer's computer
* [to do] win-builder, R-devel and R-release
* [to do] macOS builder
* [to do] GitHub Actions: Windows, macOS and Ubuntu

## R CMD check results

Ubuntu: 0 errors, 0 warnings, 1 note. The note, "unable to verify current time", comes from a computer without
access to the time server. On CRAN's machines we expect the note "New submission" only.

## Notes for the reviewers

* TABLO, GEMPACK, GTAP, GTAP-RD, GDyn and GETAB-D in DESCRIPTION are names of software, data and models.
* One example is in \dontrun{}: `build_dataset()` and its relatives need the GTAP database, which has its own licence and cannot be included.
  `example_dataset()` gives an invented dataset that all other examples, the tests and the vignettes use.
* Files are written only where the user says, and in examples and tests only in `tempdir()`.
* Examples, tests and vignettes use one core.
* No compiled code. No downstream dependencies on CRAN.
