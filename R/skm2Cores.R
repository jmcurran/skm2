#' Number of cores to use for simulation
#'
#' Chooses how many worker processes [skm2MakeTable()] and [skm2Table()]
#' use by default:
#'
#' * the option `skm2.cores`, if set (e.g. `options(skm2.cores = 2)`);
#' * otherwise the number of physical cores less one, so the machine stays
#'   responsive (falling back to logical cores if physical cores cannot be
#'   detected, and to 1 if neither can);
#' * at most 2 when running under `R CMD check` with
#'   `_R_CHECK_LIMIT_CORES_` set, as CRAN requires.
#'
#' @return A positive integer.
#' @importFrom parallel detectCores
#' @export
#' @examples
#' skm2Cores()
skm2Cores = function() {
  opt = getOption("skm2.cores")
  if (!is.null(opt)) {
    return(max(1L, as.integer(opt)))
  }

  n = suppressWarnings(detectCores(logical = FALSE))
  if (is.na(n)) {
    n = suppressWarnings(detectCores())
  }
  if (is.na(n)) {
    n = 1L
  }
  n = max(1L, as.integer(n) - 1L)

  limit = Sys.getenv("_R_CHECK_LIMIT_CORES_", "")
  if (nzchar(limit) && !identical(toupper(limit), "FALSE")) {
    n = min(n, 2L)
  }
  n
}
