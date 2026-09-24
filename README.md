# skm2

R implementation of the SKM2 divisive grouping algorithm for forensic glass
refractive indices (Triggs, Curran, Buckleton & Walsh, 1997, *Forensic
Science International* 85:1-14).

```r
library(skm2)
res <- skm2(ri)                      # ri = vector of refractive indices
res$groups

skm2(ri, table = balpha_1997)        # original 1997 critical values
skm2_table(regenerate = TRUE,        # regenerate and save your own table,
           nsim = 1e6)               # using skm2_cores() worker processes
```

## Critical value tables

* `crit_table` — built-in data set, created by `data-raw/crit_table.R`.
  **Run that script once before building the package** to create
  `data/crit_table.rda`.
* `balpha_1997` — the values from the original C program.

If `crit_table` is missing, `skm2_table()` (and hence `skm2()`) asks whether
to regenerate it, and saves the result to `skm2_table_path()`.

Simulation uses `skm2_cores()` worker processes by default: physical cores
less one, or `getOption("skm2.cores")` if set.
