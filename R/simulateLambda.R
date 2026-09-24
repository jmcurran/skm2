#' Simulate the SKM2 statistic under a single group
#'
#' Draws `nsim` samples of size `k` from a standard normal distribution and
#' returns lambda* for each. lambda* is scale-free once divided by
#' sigma^2, so sigma = 1 suffices. The work is fully vectorised and done in
#' chunks so that memory use stays around `chunk * k` doubles.
#'
#' This function is also shipped to parallel workers, so it must only use
#' base R and functions from packages attached by default (it calls
#' `rnorm()` from 'stats').
#'
#' @param k Sample size, at least 2.
#' @param nsim Number of samples.
#' @param chunk Number of samples generated at a time.
#'
#' @return A numeric vector of `nsim` simulated lambda* values.
#'
#' @importFrom stats rnorm
#' @noRd
simulateLambda = function(k, nsim, chunk = max(1000L, floor(5e6 / k))) {
  stopifnot(k >= 2)
  out = numeric(nsim)
  done = 0L

  while (done < nsim) {
    m = min(chunk, nsim - done)
    mat = matrix(rnorm(m * k), m, k)
    mat = matrix(mat[order(row(mat), mat)], m, k, byrow = TRUE)
    mat = mat - rowMeans(mat)

    s = mat[, 1]
    bMax = s^2 * k / (k - 1)
    if (k > 2) {
      for (j in 2:(k - 1)) {
        s = s + mat[, j]
        bMax = pmax(bMax, s^2 * k / (j * (k - j)))
      }
    }

    out[done + seq_len(m)] = bMax
    done = done + m
  }

  pi * out / (2 * (pi - 2))
}

#' Critical values from simulated statistics
#'
#' Uses the rule in Triggs et al. (1997): the critical value is the
#' (nsim * alpha)-th largest simulated value. Also returns an approximate
#' 95% Monte Carlo interval from the binomial distribution of order
#' statistics.
#'
#' Like `simulateLambda()`, this is shipped to parallel workers and uses
#' base R only.
#'
#' @param lam Simulated lambda* values.
#' @param alpha Vector of test sizes.
#'
#' @return A list with numeric vectors `crit`, `lower` and `upper`, one
#'   element per value of `alpha`.
#'
#' @noRd
lambdaQuantiles = function(lam, alpha) {
  n = length(lam)
  ls = sort(lam, decreasing = TRUE)
  r = pmax(1L, floor(n * alpha))
  h = ceiling(1.96 * sqrt(n * alpha * (1 - alpha)))
  list(
    crit = ls[r],
    lower = ls[pmin(n, r + h)],
    upper = ls[pmax(1L, r - h)]
  )
}

#' Simulate a single critical value
#'
#' @param k Sample size.
#' @param alpha Test size.
#' @param nsim Number of simulations.
#'
#' @return A single simulated critical value.
#'
#' @noRd
simulateCritical = function(k, alpha = 0.01, nsim = 10000) {
  lambdaQuantiles(simulateLambda(k, nsim), alpha)$crit
}
