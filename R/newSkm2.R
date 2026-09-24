#' Construct an skm2 object
#'
#' @param groups Integer group label for each observation, in input order.
#' @param nGroups Number of groups.
#' @param tests Data frame of tests, one row per test, in tree pre-order.
#' @param x The refractive indices.
#' @param sigma,alpha The settings used.
#'
#' @return An object of class `skm2`.
#'
#' @noRd
newSkm2 = function(groups, nGroups, tests, x, sigma, alpha) {
  structure(
    list(
      groups = groups, nGroups = nGroups, tests = tests,
      x = x, sigma = sigma, alpha = alpha
    ),
    class = "skm2"
  )
}
