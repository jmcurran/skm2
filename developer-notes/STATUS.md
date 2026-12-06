# skm2 status

Last updated: 2026-12-06

**Version 1.0.0 submitted to CRAN on 2026-12-06; awaiting the
confirmation email click and then CRAN's review.**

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

## Open questions

- None at present.
