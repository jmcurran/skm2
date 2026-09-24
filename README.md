# skm2

R implementation of the SKM2 divisive grouping algorithm for forensic glass
refractive indices (Triggs, Curran, Buckleton & Walsh, 1997, *Forensic
Science International* 85:1-14).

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

## Critical value tables

* `critTable` - built-in data set, created by `data-raw/critTable.R`
  (1,000,000 simulations per k, seed 1997).
* `balpha1997` - the values from the original C program.

If `critTable` is missing, `skm2Table()` (and hence `skm2()`) asks whether
to regenerate it, and saves the result to `skm2TablePath()`.

Simulation uses `skm2Cores()` worker processes by default: physical cores
less one, or `getOption("skm2.cores")` if set.
