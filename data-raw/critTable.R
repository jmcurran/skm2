## Regenerates the built-in critical value table `critTable`.
## Run from the package root (e.g. with the skm2.Rproj project open):
##   source("data-raw/critTable.R")
## then rebuild/reinstall the package.

devtools::load_all(".")
message("Using ", skm2Cores(), " worker process(es)")

critTable = skm2MakeTable(
  k = 2:99, alpha = c(0.1, 0.05, 0.01),
  nsim = 1e6, seed = 1997,
  cores = skm2Cores(), progress = TRUE
)

usethis::use_data(critTable, overwrite = TRUE, compress = "xz")
