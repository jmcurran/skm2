# skm2 <img src="man/figures/logo.png" align="right" height="139" alt="skm2 logo" />

R implementation of the SKM2 divisive grouping algorithm for forensic glass
refractive indices (Triggs, Curran, Buckleton & Walsh, 1997, *Forensic
Science International* 85:1-14).

## Installation

```r
# install.packages("remotes")
remotes::install_github("jmcurran/skm2")
```

To build the vignette as well, use
`remotes::install_github("jmcurran/skm2", build_vignettes = TRUE)` and then
`vignette("skm2")`.

## Use

```r
library(skm2)
res = skm2(ri)                       # ri = vector of refractive indices
res                                  # prints the splitting tree
plot(res)                            # draws it; plot(res, scale = "rank")
res$groups

skm2(ri, table = balpha1997)         # original 1997 critical values
skm2Table(regenerate = TRUE,         # regenerate and save your own table,
          nsim = 1e6)                # using skm2Cores() worker processes
```

## Interactive app

```r
skm2App()                            # needs shiny; readxl for .xlsx files
```

Load refractive indices or match temperatures from a file, or type them in.
Files can be `.csv`, `.txt` or `.xlsx`, either with one column per sample or
in a long layout with a `label` column, or `.td3` files from the original
Windows program; examples of each are in `inst/extdata`. When a file holds
several samples, any of them can be chosen and pooled. Temperatures are
converted with a calibration line, fitted to reference glasses or entered
directly; saved calibrations are kept at `skm2CalibrationPath()`. Choose the
level (0.90, 0.95, 0.99) and click **Group** to see the splitting tree, with
each fragment numbered in sorted order and coloured by group.

## Critical value tables

* `critTable` - built-in data set, created by `data-raw/critTable.R`
  (1,000,000 simulations per k, seed 1997).
* `balpha1997` - the values from the original C program.

If `critTable` is missing, `skm2Table()` (and hence `skm2()`) asks whether
to regenerate it, and saves the result to `skm2TablePath()`.

Simulation uses `skm2Cores()` worker processes by default: physical cores
less one, or `getOption("skm2.cores")` if set.
