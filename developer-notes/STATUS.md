# skm2 status

Last updated: 2026-12-06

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

1. Check on other platforms: `devtools::check_win_devel()`,
   `devtools::check_mac_release()`, and R-hub (`rhub::rhub_check()`, which
   needs a GitHub Actions workflow). These upload the package, so do them
   when James says to.
2. Optionally add a GitHub Actions R CMD check workflow
   (`usethis::use_github_action("check-standard")`).
3. Update `cran-comments.md` with the results, then submit with
   `devtools::release()` or `devtools::submit_cran()`.
4. Later, perhaps: host the app. Calibrations are saved in the user's own
   R data folder, so on a shared server they would be shared between users
   and lost on restart; decide first whether to keep them per session or let
   users download and upload them. Labs may also be unable to upload case
   data to a public service.

## Open questions

- Version for the first CRAN release: 0.1.0 (current) or 1.0.0.
