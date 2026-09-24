#' Group glass fragments by refractive index using SKM2
#'
#' Applies the Scott-Knott Modification 2 (SKM2) divisive algorithm of
#' Triggs et al. (1997). The refractive indices are sorted and the split into
#' two groups that maximises the between-group sum of squares \eqn{B_0} is
#' found. The statistic
#' \deqn{\lambda^* = \frac{\pi B_0}{2(\pi - 2)\sigma^2}}{lambda* = pi B0 / (2 (pi - 2) sigma^2)}
#' is compared with the critical value \eqn{\lambda^*(\alpha; k)}. If it is
#' exceeded the fragments are split, and the procedure is repeated on each
#' subgroup until no further splits are made.
#'
#' @param x Numeric vector of refractive indices. Temperatures must be
#'   converted to refractive index first.
#' @param sigma Standard deviation of a refractive index measurement
#'   (`sigma0` in the original C code).
#' @param alpha Size of each test. The original C code used 0.01, which is
#'   the default here; the worked example in the paper uses 0.05.
#' @param nsim Number of simulations used when a critical value is not in
#'   `table` (for example \eqn{k > 99}, or an untabulated `alpha`). Simulated
#'   values are cached for the session.
#' @param table Matrix of critical values with rows named by \eqn{k} and
#'   columns by \eqn{\alpha}, such as [critTable], [balpha1997] or the
#'   result of [skm2MakeTable()]. Defaults to [skm2Table()], which uses
#'   the built-in table and offers to regenerate it if it is missing.
#'
#' @return An object of class `skm2`: a list with components
#'   \describe{
#'     \item{`groups`}{integer group label for each element of `x`, in the
#'       input order. Groups are numbered in increasing refractive index.}
#'     \item{`nGroups`}{the number of groups found.}
#'     \item{`tests`}{a data frame with one row per test performed: the tree
#'       `depth`, the positions `from` and `to` (in sorted order) of the
#'       subgroup tested, its size `n`, \eqn{\lambda^*} (`lambda`), the
#'       critical value (`crit`), the position after which the split was
#'       made (`splitAfter`) and whether it was made (`split`).}
#'     \item{`x`, `sigma`, `alpha`}{the data and settings used.}
#'   }
#'   There are [print()][print.skm2()] and [plot()][plot.skm2()] methods
#'   that display the splitting tree.
#'
#' @references Triggs, C.M., Curran, J.M., Buckleton, J.S. and Walsh, K.A.J.
#'   (1997) The grouping problem in forensic glass analysis: a divisive
#'   approach. *Forensic Science International*, **85**, 1--14.
#'
#' @seealso [print.skm2()], [plot.skm2()], [skm2Table()],
#'   [skm2MakeTable()], [critTable]
#' @export
#' @examples
#' set.seed(1)
#' s = 4e-5
#' x = c(rnorm(6, 1.5180, s), rnorm(5, 1.5180 + 5 * s, s))
#' res = skm2(x)
#' res
#' res$groups
#' res$tests
#' plot(res)
#' skm2(x, alpha = 0.05)$groups
#' skm2(x, table = balpha1997)$groups
skm2 = function(x, sigma = 4e-5, alpha = 0.01, nsim = 10000,
                table = skm2Table()) {
  stopifnot(
    is.numeric(x), !anyNA(x), length(sigma) == 1, sigma > 0,
    length(alpha) == 1
  )

  k = length(x)
  if (k <= 1L) {
    return(newSkm2(
      groups = rep(1L, k), nGroups = as.integer(k > 0),
      tests = data.frame(), x = x, sigma = sigma, alpha = alpha
    ))
  }

  ord = order(x)
  res = splitGroup(x[ord], 1L, k, 0L, sigma, alpha, nsim, table)

  leaf = integer(k)
  for (g in seq_along(res$leaves)) {
    r = res$leaves[[g]]
    leaf[r[1]:r[2]] = g
  }

  groups = integer(k)
  groups[ord] = leaf
  newSkm2(
    groups = groups, nGroups = length(res$leaves),
    tests = do.call(rbind, res$tests), x = x, sigma = sigma, alpha = alpha
  )
}
