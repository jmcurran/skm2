#' Load a data set shipped with the package
#'
#' Looks in the package's lazy-data environment first, then falls back to
#' `utils::data()`, which also works under `devtools::load_all()`.
#'
#' @param name Name of the data set.
#'
#' @return The data set, or `NULL` if it is not present.
#'
#' @importFrom utils data
#' @noRd
loadDataset = function(name) {
  lazy = tryCatch(
    asNamespace("skm2")$.__NAMESPACE__.$lazydata,
    error = function(e) {
      NULL
    }
  )
  if (is.environment(lazy) && exists(name, envir = lazy, inherits = FALSE)) {
    return(get(name, envir = lazy))
  }

  e = new.env()
  suppressWarnings(data(list = name, package = "skm2", envir = e))
  if (exists(name, envir = e, inherits = FALSE)) {
    return(get(name, envir = e))
  }
  NULL
}
