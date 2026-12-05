## Submission

This is a new submission.

## R CMD check results

0 errors | 0 warnings | 0 notes

## Test environments

* local Windows 11, R 4.6.1

## Notes for reviewers

* Examples, tests and the vignette use at most 2 cores: `skm2Cores()`
  respects `_R_CHECK_LIMIT_CORES_`.
* Nothing is written to the user's file space unless the user asks to save
  a regenerated critical value table or a calibration line; both go under
  `tools::R_user_dir("skm2")`.
