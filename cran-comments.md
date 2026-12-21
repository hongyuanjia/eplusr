This is a resubmission of eplusr 0.19.0 (updating from 0.18.0).

In the previous incoming pretest, Debian passed (`Status: OK`) and Windows
passed all checks (`Status: OK`) with an overall checktime NOTE (`12 min > 10 min`).
In this resubmission, duplicate native test compilations were consolidated and
heavy/subprocess tests are skipped on CRAN to reduce Windows check time well
below 10 minutes.

## R CMD check results

0 errors | 0 warnings | 0 notes

## Reverse dependencies

There are currently no downstream dependencies for this package.
