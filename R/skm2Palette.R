#' Colours for SKM2 groups
#'
#' A colour-blind-friendly qualitative palette, based on Okabe and Ito
#' (2008) with two colours from Tol (2021), ordered so that each colour is
#' as different as possible from the one before it. Groups are numbered in
#' increasing refractive index, so neighbouring groups in a plot always get
#' clearly different colours. Yellow is left out because it is hard to see
#' on white.
#'
#' There are 8 colours; for more groups they are recycled, so group 9 has
#' the same colour as group 1, and so on. Groups are also labelled by
#' number in [plot.skm2()], so colour is never the only cue.
#'
#' @param n Number of colours.
#'
#' @return A character vector of `n` hex colours.
#'
#' @references Okabe, M. and Ito, K. (2008) *Color Universal Design (CUD):
#'   How to make figures and presentations that are friendly to colorblind
#'   people*. <https://jfly.uni-koeln.de/color/>
#'
#'   Tol, P. (2021) *Colour schemes*. SRON technical note
#'   SRON/EPS/TN/09-002.
#'
#' @seealso [plot.skm2()]
#' @export
#' @examples
#' skm2Palette(4)
#' barplot(rep(1, 8), col = skm2Palette(8), border = NA)
skm2Palette = function(n) {
  cols = c(
    "#0072B2", "#E69F00", "#009E73", "#CC79A7",
    "#56B4E9", "#D55E00", "#882255", "#999933"
  )
  rep_len(cols, n)
}
