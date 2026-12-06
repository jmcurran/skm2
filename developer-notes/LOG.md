# skm2 development log

Newest first. Earlier entries are summarised from the commit messages.

## 2026-12-06 (branch `sigma-sensitivity`)

- Created branch `sigma-sensitivity` from `master` (left unchanged while
  CRAN reviews 1.0.0). Version 1.0.0.9000; NEWS development section.
- Added `skm2Sensitivity()`, `skm2GroupsAt()` and print and plot methods,
  with the internal `fullTree()`. Why: split points don't depend on sigma,
  so one tree gives the number of groups for every sigma as a step function.
- Moved the computation of lambda* into `lambdaFromB0()`, which `skm2()` now
  calls (same expression, same results). This lets `sigmaThreshold()` put
  the step boundaries exactly where `skm2()`'s test changes.
- App: Sensitivity tab; sigma input in units of 1e-5, set by clicking the
  plot; the grouping follows sigma and level after Group has been clicked
  (previously any change cleared it).
- Following James's review: a Log/Linear switch for the sensitivity plot
  in the app, and shorter tables. Real data give one interval per split
  (about 56 for `caseRI.csv`), so `print()` and the app show a window
  centred on the current sigma, with counts of the intervals left out.
- Tests compare with `skm2()` over a grid and at every step boundary for
  alpha 0.1, 0.05 and 0.01, on simulated data and `caseRI.csv`.
- `devtools::check(cran = TRUE)`: 0 errors, 0 warnings, 0 notes.

## 2026-12-06

- Created the public GitHub repo jmcurran/skm2 and pushed `master`.
- Added `URL` and `BugReports` to `DESCRIPTION`; dropped `devtools` and
  `usethis` from Suggests (not used in code or tests); added `knitr` and
  `rmarkdown` for the vignette.
- Added `NEWS.md`, `cran-comments.md` and the vignette
  "Grouping glass fragments with SKM2" (simulated example, `caseRI.csv`,
  the effect of alpha, critical values, the app).
- README: installation from GitHub; app description brought up to date
  (several samples, long and wide layouts, `.td3`).
- Added `developer-notes/` (`STATUS.md`, this log); excluded from the build.
- `devtools::check(cran = TRUE)` gives 0 errors, 0 warnings, 0 notes.
- Platform checks: win-builder R-devel and R-release, 1 NOTE each (new
  submission; author names flagged as misspelled). Added the R-hub workflow;
  all R-hub platforms OK except nosuggests, which fails only on rebuilding
  the vignette without `rmarkdown` (expected). Skipped the macOS builder at
  James's request.
- Bumped to 1.0.0 and submitted to CRAN (built tarball 105.5 KB). Used the
  steps of `devtools::submit_cran()` directly because its yes/no prompts
  cannot be answered from Claude Code.
- Added a hex logo (`man/figures/logo.png`, drawn by `data-raw/logo.R` with
  base graphics and 'ragg'): a splitting tree in the style of `plot.skm2()`
  with clusters of glass chips in `skm2Palette()` colours at the leaves.
  Shown in the README. Added after the CRAN submission, so it will first
  ship in the next release.
- Why: James was unsure whether the next step was CRAN or hosting the app;
  CRAN came first as the smaller job, and it also gives labs an easy way to
  run the app locally.

## 2026-09-25

- Read `.csv`, `.txt` and `.xlsx` files in long or wide layouts
  (`readSamples()`), with example files in `inst/extdata` rebuilt by
  `data-raw/extdata.R`; accept `ri` value columns; warn on mixed scales.
- App: pool any samples from `.td3` files, default level 0.95, remember the
  last calibration.
- Plot: dodge numbered fragment nodes so none overlap; spread crowded trees
  by least squares and shorten labels to fit.
- Read `.td3` files from the original Windows program.
- Added the Shiny app `skm2App()`, calibration lines and `skm2Palette()`.

## 2026-09-24

- Added the `skm2` S3 class with `print()` and `plot()` methods.
- Refactored to James's R style conventions.
- Initial implementation of the algorithm and critical value tables.
