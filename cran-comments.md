## Resubmission

BayesPostEst was archived on 2026-12-12 because check issues were not corrected
in time. This release (0.4.2) fixes the test failures seen with JAGS 5: tests
that compared exact printed MCMC output now use a numeric tolerance.

## Test environments

* local macOS (x86_64), R 4.1.0, JAGS 4.3.0
* GitHub Actions, Ubuntu, R release, JAGS 5.0.3
* win-builder, R-devel (2026-12-25 r91158 ucrt)

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission; package was archived on CRAN. The flagged words are author
  names and "postestimation", which are spelled correctly.

## Reverse dependencies

There are currently no reverse dependencies.