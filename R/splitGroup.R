#' Recursively split a sorted group
#'
#' Tests the sorted values `xs[lo:hi]` and, if the test rejects a single
#' group, splits at the best position and recurses into both halves. Groups
#' of size one are not tested.
#'
#' @param xs Sorted refractive indices.
#' @param lo,hi Positions in `xs` bounding the group.
#' @param depth Depth in the tree, starting at 0.
#' @param sigma,alpha,nsim,table As for `skm2()`.
#'
#' @return A list with `leaves`, a list of `c(lo, hi)` pairs for the final
#'   groups in increasing order, and `tests`, a list of one-row data frames,
#'   one per test, in the order the tests were made.
#'
#' @noRd
splitGroup = function(xs, lo, hi, depth, sigma, alpha, nsim, table) {
  n = hi - lo + 1L
  if (n < 2L) {
    return(list(leaves = list(c(lo, hi)), tests = list()))
  }

  st = skm2Lambda(xs[lo:hi], sigma)
  crit = lookupCrit(n, alpha, nsim, table)
  didSplit = st$lambda > crit
  splitAfter = NA_integer_
  if (didSplit) {
    splitAfter = lo + st$split - 1L
  }

  test = data.frame(
    depth = depth, from = lo, to = hi, n = n,
    lambda = st$lambda, crit = crit,
    splitAfter = splitAfter, split = didSplit
  )

  if (!didSplit) {
    return(list(leaves = list(c(lo, hi)), tests = list(test)))
  }

  left = splitGroup(xs, lo, splitAfter, depth + 1L, sigma, alpha, nsim, table)
  right = splitGroup(xs, splitAfter + 1L, hi, depth + 1L, sigma, alpha, nsim, table)
  list(
    leaves = c(left$leaves, right$leaves),
    tests = c(list(test), left$tests, right$tests)
  )
}
