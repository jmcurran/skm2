# skm2 status

Last updated: 2026-12-06

This file is on branch `sigma-sensitivity` (development version
1.0.0.9000), which adds a sensitivity analysis for sigma. `master` holds
the 1.0.0 CRAN submission and is left alone until CRAN replies; CRAN fixes
go on `master` and are merged into this branch.

**Version 1.0.0 submitted to CRAN on 2026-12-06 and confirmed by email;
awaiting CRAN's review.**

## Where things stand

- The algorithm, the `skm2` class with its print and plot methods, the
  critical value tables and the Shiny app (`skm2App()`) are complete.
- The app reads `.csv`, `.txt`, `.xlsx` and `.td3` files, pools any chosen
  samples, and converts temperatures with saved calibration lines.
- Public GitHub repo: <https://github.com/jmcurran/skm2> (branch `master`,
  which James prefers to keep).
- Prepared for CRAN: `NEWS.md`, `cran-comments.md`, a vignette
  (`vignettes/skm2.Rmd`), and `URL` and `BugReports` in `DESCRIPTION`.
  `devtools::check(cran = TRUE)` (`--as-cran`, with the PDF manual) gives
  0 errors, 0 warnings, 0 notes on Windows, R 4.6.1.
- `skm2Cores()` already caps workers at 2 under `_R_CHECK_LIMIT_CORES_`.

## Sensitivity to sigma (branch `sigma-sensitivity`)

Added, not yet merged into `master`:

- `skm2Sensitivity(x, alpha, nsim, table)`: builds the full splitting tree
  once (`fullTree()`; split points don't depend on sigma) and, for each
  alpha, gives each internal node `sigmaCrit` and `sigmaEff` (minimum over
  ancestors). `steps` lists the intervals [sigmaLower, sigmaUpper) and the
  number of groups on each. It accepts an `skm2` object, and alpha can be a
  vector.
- Exact agreement with `skm2()`: lambda* is computed in one place
  (`lambdaFromB0()`), and `sigmaThreshold()` nudges each `sigmaCrit` by single
  units in the last place to the smallest double where lambda* <= crit. So
  `sigma < sigmaCrit` gives the same result as `lambda > crit`, even exactly at
  step boundaries. The tests check this at every boundary for `caseRI.csv`
  and for simulated data.
- `skm2GroupsAt()`, `print()` (sigma in units of 1e-5; shows `n = 15`
  intervals centred on `sigma = 4e-5`, marked, with counts of those left
  out; `n = Inf` for all) and `plot()` (step plot; `logX`; one line per
  alpha; vertical line at `sigma`).
- App: Sensitivity tab (step plot with a Log/Linear switch, log by default;
  optional all three levels; table of the 11 intervals around the current
  sigma, which is in bold; one-line summary). Clicking the plot sets sigma. There is
  still one sigma input, in the sidebar, now in units of 1e-5. Behaviour
  change: after Group is clicked, changing sigma or the level regroups
  straight away. Only new data need Group again.
- Vignette section "How sensitive is the grouping to sigma?"; NEWS entry.
- `devtools::check(cran = TRUE)`: 0 errors, 0 warnings, 0 notes.

## Next steps

1. Platform checks done (2026-12-06): win-builder R-devel and R-release give
   only the usual new-submission NOTE (author names flagged as misspelled,
   explained in `cran-comments.md`). R-hub (`.github/workflows/rhub.yaml`):
   OK on linux, ubuntu-release, ubuntu-next, windows, macos, macos-arm64.
   The nosuggests run fails only because the vignette needs `rmarkdown`;
   examples and tests pass without Suggests. The macOS builder is skipped:
   James finds it never works; R-hub covers macOS.
2. Optionally add a GitHub Actions R CMD check workflow
   (`usethis::use_github_action("check-standard")`).
3. Submitted 1.0.0 on 2026-12-06 (`CRAN-SUBMISSION` records the commit).
   James must click the link in CRAN's confirmation email. If CRAN asks for
   changes, fix them, say what changed under a "Resubmission" heading at
   the top of `cran-comments.md`, and follow the reviewer's lead on whether
   the version needs to go up.
   Once accepted: `usethis::use_github_release()` to tag it, then bump the
   development version to 1.0.0.9000 and add a `# skm2 (development
   version)` heading to `NEWS.md`.
4. Later, perhaps: host the app. Calibrations are saved in the user's own
   R data folder, so on a shared server they would be shared between users
   and lost on restart; decide first whether to keep them per session or let
   users download and upload them. Labs may also be unable to upload case
   data to a public service.

5. Later idea: allow for uncertainty in sigma. If sigma^2 is estimated
   with nu degrees of freedom (a scaled-inverse-chi^2 prior on sigma^2),
   scale the null distribution of lambda* by nu / chisq_nu. Critical
   values would then be indexed by k, alpha and nu (a 3-d table, or
   simulation on demand with the same per-k RNG streams).
6. Merge `sigma-sensitivity` into `master` once CRAN has accepted 1.0.0
   (merge any CRAN fixes from `master` into this branch first).

## Open questions

- None at present.
