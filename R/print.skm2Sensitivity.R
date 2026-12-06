#' Print an SKM2 sensitivity analysis
#'
#' Prints, for each level, the intervals of \eqn{\sigma} over which the
#' number of groups is constant. \eqn{\sigma} is shown in units of
#' \eqn{10^{-5}}. Each interval includes its lower end but not its upper
#' end.
#'
#' @param x An object of class `skm2Sensitivity`, from [skm2Sensitivity()].
#' @param digits Significant digits for \eqn{\sigma}.
#' @param ... Not used.
#'
#' @return `x`, invisibly.
#'
#' @seealso [skm2Sensitivity()], [plot.skm2Sensitivity()]
#' @export
#' @examples
#' x = c(1.51800, 1.51801, 1.51803, 1.51830, 1.51832, 1.51833)
#' skm2Sensitivity(x, alpha = c(0.05, 0.01), table = balpha1997)
print.skm2Sensitivity = function(x, digits = 3, ...) {
  n = length(x$x)
  cat(sprintf(
    "SKM2 sensitivity to sigma: %d fragment%s\n", n, pluralS(n)
  ))
  for (a in x$alpha) {
    cat(sprintf("\nalpha = %s\n", format(a)))
    tab = sensitivityTable(x, a, digits)
    names(tab) = c("sigma from (x 1e-5)", "to", "groups")
    print(tab, row.names = FALSE, right = TRUE)
  }
  invisible(x)
}

#' Table of sigma intervals for one level
#'
#' @param object An `skm2Sensitivity` object.
#' @param alpha One of its levels.
#' @param digits Significant digits for sigma.
#'
#' @return A data frame with character columns `from` and `to` (sigma in
#'   units of 1e-5) and integer column `nGroups`.
#'
#' @noRd
sensitivityTable = function(object, alpha, digits = 3) {
  st = object$steps[object$steps$alpha == alpha, ]
  data.frame(
    from = formatSigma(st$sigmaLower, digits),
    to = formatSigma(st$sigmaUpper, digits),
    nGroups = st$nGroups
  )
}

#' Format sigma in units of 1e-5
#'
#' @param s Values of sigma.
#' @param digits Significant digits.
#'
#' @return A character vector; infinite values are shown as `"Inf"`.
#'
#' @noRd
formatSigma = function(s, digits = 3) {
  out = formatC(s * 1e5, format = "fg", digits = digits)
  out[is.infinite(s)] = "Inf"
  trimws(out)
}
