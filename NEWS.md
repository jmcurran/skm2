# skm2 (development version)

## Sensitivity to sigma

* `skm2Sensitivity()` finds the number of groups for every value of the
  measurement standard deviation sigma at once, from a single splitting tree.
  It works for several levels of alpha together. Its `print()` method lists
  the intervals of sigma over which the number of groups is constant, around
  a chosen sigma, and its `plot()` method draws the number of groups against
  sigma as a step plot, on a linear or log scale.
* `skm2GroupsAt()` gives the groups at any sigma from a sensitivity analysis.
  They are always identical to those from `skm2()`.
* `skm2App()` has a new Sensitivity tab with the step plot (log or linear
  scale), the intervals around the current sigma and a one-line summary for
  the samples chosen. Clicking the plot
  sets sigma. Sigma is now entered in units of 1e-5, and once the data have
  been grouped, changing sigma or the level regroups them straight away.

# skm2 1.0.0

First release.

## Grouping

* `skm2()` groups glass fragments by refractive index with the SKM2 divisive
  algorithm of Triggs, Curran, Buckleton and Walsh (1997). It returns an
  object of class `skm2` holding the group of each fragment and every test
  performed.
* `print()` shows the splitting tree as text, and `plot()` draws it above a
  strip of the fragments coloured by group, on the refractive index scale or
  in sorted order. Crowded trees are spread out so that labels and fragments
  do not overlap.
* `skm2Palette()` gives the default group colours: eight colours, checked for
  colour blindness, ordered so that neighbouring groups contrast.

## Critical values

* `critTable` holds critical values for k = 2 to 99 and alpha = 0.1, 0.05 and
  0.01, simulated with 1,000,000 samples per k. `balpha1997` holds the values
  used by the original 1997 program.
* `skm2MakeTable()` simulates a table in parallel. Each k has its own random
  number stream, so the result for a given seed does not depend on the
  number of cores.
* `skm2Table()` returns the table in use, and can regenerate one and save it
  at `skm2TablePath()`. Values that are not in the table are simulated when
  needed and kept for the session.

## Interactive app

* `skm2App()` is a 'shiny' app for grouping without code. It reads `.csv`,
  `.txt` and `.xlsx` files with one column per sample or in a long layout,
  and `.td3` files from the original Windows program. Any of the samples in
  a file can be chosen and pooled.
* Match temperatures are converted to refractive indices with a calibration
  line, fitted to reference glasses or entered directly. Calibrations can be
  saved by name at `skm2CalibrationPath()`, and the last one used is filled
  in when the app starts.
