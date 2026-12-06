## Submission

This is a new submission.

## R CMD check results

0 errors | 0 warnings | 1 note

* checking CRAN incoming feasibility ... NOTE
  New submission

  Possibly misspelled words in DESCRIPTION: Buckleton, Curran, Knott, SKM,
  Triggs

  These are correctly spelled: Triggs, Curran and Buckleton are authors of
  the paper the package implements, Scott-Knott is the method it modifies,
  and SKM2 is the method's name.

## Test environments

* local Windows 11, R 4.6.1
* win-builder, R-devel (2026-11-17 r90926) and R-release (4.6.2)
* R-hub: Linux (R-devel), Ubuntu (R-release and R-next), Windows (R-devel),
  macOS (R-devel, x86_64 and arm64): all OK

## Notes for reviewers

* Examples, tests and the vignette use at most 2 cores: `skm2Cores()`
  respects `_R_CHECK_LIMIT_CORES_`.
* Nothing is written to the user's file space unless the user asks to save
  a regenerated critical value table or a calibration line; both go under
  `tools::R_user_dir("skm2")`.
