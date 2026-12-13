## Resubmission

This is a resubmission. In the donttest check, running the tests had CPU time 3.2 times elapsed time. The models predict with 'xgboost', which used all cores. The tests now limit 'xgboost' to two threads, as they already did for 'data.table'.

## Release summary

This is a major release that

* rebuilds the win probability, go for it, punt and field goal models, which now ship with the package,
* adds overtime decisions and a bootstrap measure of how sure a recommendation is, and
* drops the dependency on nflfastR and several other packages.

## R CMD check results

0 errors | 0 warnings | 0 notes

## revdepcheck results

We checked 1 reverse dependency, comparing R CMD check results across CRAN
and dev versions of this package.

 * We saw 0 new problems
 * We failed to check 0 packages
