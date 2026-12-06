#' Maximum between-group sum of squares over ordered splits
#'
#' For a sorted vector of length k, computes the between-group sum of
#' squares for each of the k - 1 splits into a lower and an upper group,
#' and returns the largest. With centred data the between-group sum of
#' squares for a split after position j is S_j^2 k / (j (k - j)), where S_j
#' is the cumulative sum. Centring also avoids cancellation error, since
#' refractive indices are about 1.52 but differ in the fifth decimal place.
#'
#' @param xs A numeric vector sorted into ascending order.
#'
#' @return A list with `b0`, the maximum between-group sum of squares, and
#'   `split`, the size of the lower group at the maximum. Ties go to the
#'   first maximum, as in the original C code.
#'
#' @noRd
skm2B0 = function(xs) {
  k = length(xs)
  s = cumsum(xs - mean(xs))[-k]
  j = seq_len(k - 1L)
  b = s^2 * k / (j * (k - j))
  jStar = which.max(b)
  list(b0 = b[jStar], split = jStar)
}

#' The SKM2 test statistic
#'
#' Computes lambda* = pi B0 / (2 (pi - 2) sigma^2) for a sorted vector.
#'
#' @param xs A numeric vector sorted into ascending order.
#' @param sigma The measurement standard deviation.
#'
#' @return A list with `lambda`, the statistic, and `split`, the size of the
#'   lower group for the best split.
#'
#' @noRd
skm2Lambda = function(xs, sigma = 4e-5) {
  b = skm2B0(xs)
  list(lambda = lambdaFromB0(b$b0, sigma), split = b$split)
}

#' lambda* from the between-group sum of squares
#'
#' The one place where lambda* is computed, so that `skm2()` and
#' `skm2Sensitivity()` round it identically and agree exactly at the
#' boundaries between steps.
#'
#' @param b0 Between-group sum of squares.
#' @param sigma The measurement standard deviation.
#'
#' @return lambda* = pi B0 / (2 (pi - 2) sigma^2); vectorised.
#'
#' @noRd
lambdaFromB0 = function(b0, sigma) {
  pi * b0 / (2 * (pi - 2) * sigma^2)
}
