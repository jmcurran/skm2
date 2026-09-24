## Regenerates the built-in critical value table `crit_table`.
## Run from the package root (e.g. with the skm2.Rproj project open):
##   source("data-raw/crit_table.R")
## then rebuild/reinstall the package.

devtools::load_all(".")
message("Using ", skm2_cores(), " worker process(es)")

crit_table <- skm2_make_table(k = 2:99, alpha = c(0.1, 0.05, 0.01),
                              nsim = 1e6, seed = 1997,
                              cores = skm2_cores(), progress = TRUE)

usethis::use_data(crit_table, overwrite = TRUE, compress = "xz")
