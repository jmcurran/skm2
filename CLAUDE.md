# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

An R package implementing the SKM2 divisive grouping algorithm for forensic glass refractive indices (Triggs, Curran, Buckleton & Walsh, 1997).

## Developer notes

`developer-notes/STATUS.md` (where things stand, next steps) and `developer-notes/LOG.md` (dated log). Read them first; update and commit them before finishing. The folder is excluded from the build.

## Commands

Run these from the package root:

```sh
Rscript -e 'devtools::document()'                  # regenerate man/ and NAMESPACE (never edit them by hand)
Rscript -e 'devtools::test()'                      # all tests (testthat edition 3)
Rscript -e 'devtools::test(filter = "skm2Tree")'   # one file: tests/testthat/test-skm2Tree.R
Rscript -e 'devtools::check(manual = FALSE)'       # R CMD check; should give 0 errors/warnings/notes
Rscript -e 'devtools::load_all(); skm2App()'       # run the Shiny app
```

`source("data-raw/critTable.R")` regenerates the built-in `critTable` (1e6 simulations per k, seed 1997). It takes a long time and uses several cores.

## Code style

Follow the user-level `r-development-style` skill (James's R conventions). Things specific to this package:

- It is unreleased, so exported names can change without adding aliases for the old ones.
- Keep roughly one function (plus its private helpers) per file in `R/`, with the file named after the main function.
- `cli`, `shiny` and `readxl` are in Suggests, so call them as `pkg::fun()` after a `requireNamespace()` check.
- In tests, use `balpha1997` as the `table` so results are fixed.

## Architecture

**Grouping:** `skm2()` sorts `x` and calls `splitGroup()`, which recurses over `(lo, hi)` index ranges of the sorted vector. At each node, `skm2Lambda()` computes λ* from the maximum between-group sum of squares; the data are centred to avoid cancellation error, since RIs are about 1.52 but differ in the 5th decimal place. `lookupCrit()` then compares it with the critical value. The result is an `skm2` S3 object (`newSkm2()`) holding `groups` (in input order), `nGroups`, `tests` (one row per test, in pre-order) and `x`, `sigma`, `alpha`.

**Tree:** `skm2Tree()` rebuilds the full node data frame from `tests`. Singleton groups are never tested, so they have no row in `tests` and are added here as untested leaves. Both `print.skm2()` (ASCII tree) and `plot.skm2()` use it. In `plot.skm2()`, `stripLayout()` must be called between `plot.new()` and `plot.window()`, because the size of the numbered nodes and the number of staggered rows decide the lower y-limit.

**Critical values:** tables are matrices with rows named by k (`"2"`–`"99"`) and columns by alpha (`"0.1"`, `"0.05"`, `"0.01"`).
- `skm2Table()` looks for a table in this order: the session cache (`skm2Cache`, in `cache.R`), then a user-regenerated table at `skm2TablePath()` (`tools::R_user_dir`), then the built-in `critTable`. If none is found it offers to regenerate one, or falls back to `balpha1997` with a warning.
- If k or alpha isn't in the table, `lookupCrit()` simulates the value and caches it in `skm2Cache`.
- Non-interactive callers such as the app must pass `skm2Table(ask = FALSE)` so the code never prompts.

**Simulation:** `skm2MakeTable()` gives each k its own L'Ecuyer-CMRG stream (`rngState.R`), so results for a given seed don't depend on the number of cores. It restores the caller's RNG state afterwards. Functions sent to `parallel` workers (`simulateLambda()`, `runTableTask()`) must use only base R and default packages. They are detached from the namespace with `makePortable()` so that they also work under `load_all()`.

**Shiny app** (`skm2App.R`):
- `appServer(calPath)` is a factory that returns the server function. This lets tests pass a temporary calibration path through `shiny::testServer(appServer(path), ...)`, and it keeps the reactives in the server's own environment, where `testServer` can see them.
- The `ri()` and `calibration()` reactives return either a value or a character message explaining why none is available. The `is.character()` checks rely on this.
- A grouping result is shown only while it still matches the current data and settings (the `current()` reactive).
- Files are read by `readSamples()` (`readSamples.R`), which returns a list of samples built by `newSample()` (`name`, `type`, `notes`, `row`, `value`). A `.csv`, `.txt` or `.xlsx` file is either long (header with a `label` column and one value column named `temp`, `temperature`, `ri` or `value`) or wide (one column per sample, optional header). `.td3` files from the original Windows program go to `readTd3()`. Examples of every format are in `inst/extdata`; the `.csv`/`.xlsx` ones are rebuilt from the `.td3` files by `data-raw/extdata.R`. Whether values are RIs or temperatures is guessed from the values alone (`guessMeasurementType()`: 1.3 to 2 is RI), never from column names. When a file has several samples, the app lets any of them, control or recovered, be selected and pooled; the original `group.c` grouped one column at a time.
- Other supporting code is in `readMeasurements.R` (typed-in values), `calibration.R` (linear temperature→RI fit; named calibrations saved at `skm2CalibrationPath()`; the last calibration used is kept in `lastCalibration.rds` beside it and filled in at startup) and `skm2Palette.R`. The palette is a fixed 8-colour order that is colour-blind-checked and chosen for contrast between neighbouring groups. It is also the default for `plot.skm2()`.
