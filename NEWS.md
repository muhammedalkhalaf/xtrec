# xtrec 1.0.2

* A missing value in `var` was skipped inside the recursive sums while the printed T stayed that of the full panel, so the statistic was not the one of the test. Missing and infinite values now stop with an error that names the rows.
* A repeated pair of panel and time, and missing identifiers, stop with an error.
* A period that is missing in every panel gives a warning; the statistic does not change.
* `maxlag` is documented as having an effect only with `robust = TRUE`, and gives a warning otherwise.
* Results on complete panels are identical to version 1.0.1.

# xtrec 1.0.1

* Corrected the DOI of Westerlund (2015) to 10.1016/j.jeconom.2014.06.015 in DESCRIPTION, NEWS, README, R and Rd files. No changes to code.

# xtrec 1.0.0

* Initial CRAN release.
* Implements the t-REC (iid errors) and t-RREC (robust) panel unit root tests
  from Westerlund (2015) <doi:10.1016/j.jeconom.2014.06.015>.
* Supports polynomial trend degrees 0, 1, 2, ...
* Asymptotic bias coefficients a_p and b_p computed analytically.
* Panel-level summary statistics for heterogeneity assessment.
