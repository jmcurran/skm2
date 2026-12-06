#' Print an SKM2 sensitivity analysis
#'
#' Prints, for each level, the intervals of \eqn{\sigma} over which the
#' number of groups is constant. \eqn{\sigma} is shown in units of
#' \eqn{10^{-5}}. Each interval includes its lower end but not its upper
#' end. With many fragments there are many intervals, so by default only
#' `n` of them are shown, centred on the interval that holds `sigma`, which
#' is marked.
#'
#' @param x An object of class `skm2Sensitivity`, from [skm2Sensitivity()].
#' @param sigma The value of \eqn{\sigma} to centre the table on and mark,
#'   or `NULL` to show the largest values of \eqn{\sigma} with no mark.
#' @param n The most intervals to show for each level; `Inf` for all.
#' @param digits Significant digits for \eqn{\sigma}.
#' @param ... Not used.
#'
#' @return `x`, invisibly.
#'
#' @seealso [skm2Sensitivity()], [plot.skm2Sensitivity()]
#' @export
#' @examples
#' x = c(1.51800, 1.51801, 1.51803, 1.51830, 1.51832, 1.51833)
#' sens = skm2Sensitivity(x, alpha = c(0.05, 0.01), table = balpha1997)
#' sens
#' print(sens, sigma = 1e-5, n = 3)
print.skm2Sensitivity = function(x, sigma = 4e-5, n = 15, digits = 3, ...) {
  nx = length(x$x)
  cat(sprintf(
    "SKM2 sensitivity to sigma: %d fragment%s\n", nx, pluralS(nx)
  ))
  for (a in x$alpha) {
    cat(sprintf("\nalpha = %s\n", format(a)))
    tab = sensitivityTable(x, a, sigma, n, digits)
    if (attr(tab, "before") > 0L) {
      cat(sprintf(
        "  ... %d interval%s with smaller sigma\n",
        attr(tab, "before"), pluralS(attr(tab, "before"))
      ))
    }
    out = data.frame(
      tab$from, tab$to, tab$nGroups, ifelse(tab$current, "<- sigma", "")
    )
    names(out) = c("sigma from (x 1e-5)", "to", "groups", "")
    print(out, row.names = FALSE, right = TRUE)
    if (attr(tab, "after") > 0L) {
      cat(sprintf(
        "  ... %d interval%s with larger sigma\n",
        attr(tab, "after"), pluralS(attr(tab, "after"))
      ))
    }
  }
  invisible(x)
}

#' Table of sigma intervals for one level
#'
#' @param object An `skm2Sensitivity` object.
#' @param alpha One of its levels.
#' @param sigma Sigma to centre on and mark, or `NULL`.
#' @param n The most rows to keep.
#' @param digits Significant digits for sigma.
#'
#' @return A data frame with character columns `from` and `to` (sigma in
#'   units of 1e-5), integer column `nGroups` and logical column `current`
#'   (the interval holding `sigma`). Attributes `before` and `after` count
#'   the rows left out with smaller and larger sigma.
#'
#' @noRd
sensitivityTable = function(object, alpha, sigma = NULL, n = Inf,
                            digits = 3) {
  st = object$steps[object$steps$alpha == alpha, ]
  rows = nrow(st)
  hit = NA_integer_
  centre = rows
  if (!is.null(sigma) && !is.na(sigma)) {
    hit = findInterval(sigma, st$sigmaLower)
    centre = hit
  }
  keep = windowRows(rows, centre, n)

  tab = data.frame(
    from = formatSigma(st$sigmaLower[keep], digits),
    to = formatSigma(st$sigmaUpper[keep], digits),
    nGroups = st$nGroups[keep],
    current = keep %in% hit
  )
  attr(tab, "before") = min(keep) - 1L
  attr(tab, "after") = rows - max(keep)
  tab
}

#' A window of rows around a centre
#'
#' @param rows Number of rows.
#' @param centre The row to centre on.
#' @param n Size of the window.
#'
#' @return Up to `n` consecutive row numbers including `centre`, moved
#'   inwards at either end.
#'
#' @noRd
windowRows = function(rows, centre, n) {
  if (rows <= n) {
    return(seq_len(rows))
  }
  start = centre - (n - 1) %/% 2
  start = max(1, min(start, rows - n + 1))
  seq.int(start, length.out = n)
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
