#' Plot the number of groups against sigma
#'
#' Draws the number of groups [skm2()] gives as a step function of the
#' measurement standard deviation \eqn{\sigma}, with one line for each
#' level in the object. \eqn{\sigma} is plotted in units of \eqn{10^{-5}}.
#'
#' @param x An object of class `skm2Sensitivity`, from [skm2Sensitivity()].
#' @param sigma Value of \eqn{\sigma} to mark with a vertical line, or
#'   `NULL` for none.
#' @param logX Use a log scale for \eqn{\sigma}?
#' @param xlim Range of \eqn{\sigma}, in units of \eqn{10^{-5}}. By default
#'   it runs from 0 (or, on a log scale, half the smallest step) to 1.5
#'   times the largest step, and includes `sigma`.
#' @param col Colours, one per level.
#' @param legend Show a legend when there are several levels?
#' @param xlab,ylab,main Axis labels and title.
#' @param ... Passed to [plot.default()].
#'
#' @return `x`, invisibly.
#'
#' @seealso [skm2Sensitivity()], [print.skm2Sensitivity()]
#' @importFrom graphics abline axis axTicks lines plot.default
#' @export
#' @examples
#' set.seed(1)
#' s = 4e-5
#' x = c(rnorm(6, 1.5180, s), rnorm(5, 1.5180 + 5 * s, s))
#' sens = skm2Sensitivity(x, alpha = c(0.1, 0.05, 0.01))
#' plot(sens)
#' plot(sens, logX = TRUE, sigma = 2e-5)
plot.skm2Sensitivity = function(x, sigma = 4e-5, logX = FALSE, xlim = NULL,
                                col = skm2Palette(length(x$alpha)),
                                legend = TRUE,
                                xlab = expression(sigma ~ (10^-5)),
                                ylab = "Number of groups", main = "", ...) {
  st = x$steps
  u = 1e-5
  cuts = st$sigmaLower[st$sigmaLower > 0] / u
  if (is.null(xlim)) {
    xlim = sensitivityXlim(cuts, sigma / u, logX)
  }
  ymax = max(1L, st$nGroups)

  plot.default(
    NA,
    xlim = xlim, ylim = c(min(st$nGroups), ymax), log = if (logX) "x" else "",
    xlab = xlab, ylab = ylab, main = main, xaxt = "n", ...
  )
  ## Plain numbers rather than 5e-02 on a log scale
  at = axTicks(1)
  axis(1, at = at, labels = format(at,
    scientific = FALSE, drop0trailing = TRUE, trim = TRUE
  ))
  if (!is.null(sigma)) {
    abline(v = sigma / u, lty = 2, col = "grey40")
  }

  col = rep_len(col, length(x$alpha))
  for (i in seq_along(x$alpha)) {
    s = st[st$alpha == x$alpha[i], ]
    from = pmax(s$sigmaLower / u, xlim[1])
    keep = from < xlim[2]
    ## The last interval kept runs on to the edge of the plot
    xs = c(from[keep], xlim[2])
    ys = c(s$nGroups[keep], s$nGroups[max(which(keep))])
    lines(xs, ys, type = "s", col = col[i], lwd = 2)
  }

  if (legend && length(x$alpha) > 1L) {
    graphics::legend(
      "topright",
      legend = paste("alpha =", format(x$alpha)), col = col, lwd = 2,
      bty = "n"
    )
  }
  invisible(x)
}

#' Default range of sigma for the sensitivity plot
#'
#' @param cuts Positive step boundaries, in units of 1e-5.
#' @param sigma The sigma to mark, in units of 1e-5, or `NULL`.
#' @param logX Log scale?
#'
#' @return A length-2 numeric range.
#'
#' @noRd
sensitivityXlim = function(cuts, sigma, logX) {
  marks = c(cuts, sigma)
  if (length(marks) == 0L) {
    marks = 4
  }
  upper = 1.5 * max(marks)
  lower = 0
  if (logX) {
    lower = min(marks) / 2
  }
  c(lower, upper)
}
