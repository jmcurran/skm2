# skm2 development log

Newest first. Earlier entries are summarised from the commit messages.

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
