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
#'   columns by \eqn{\alpha}, such as [crit_table], [balpha_1997] or the
#'   result of [skm2_make_table()]. Defaults to [skm2_table()], which uses
#'   the built-in table and offers to regenerate it if it is missing.
#'
#' @return A list with components
#'   \describe{
#'     \item{`groups`}{integer group label for each element of `x`, in the
#'       input order. Groups are numbered in increasing refractive index.}
#'     \item{`n_groups`}{the number of groups found.}
#'     \item{`tests`}{a data frame with one row per test performed: the tree
#'       depth, the positions (in sorted order) of the subgroup tested, its
#'       size, \eqn{\lambda^*}, the critical value, where the split was made
#'       and whether it was made.}
#'   }
#'
#' @references Triggs, C.M., Curran, J.M., Buckleton, J.S. and Walsh, K.A.J.
#'   (1997) The grouping problem in forensic glass analysis: a divisive
#'   approach. *Forensic Science International*, **85**, 1--14.
#'
#' @seealso [skm2_table()], [skm2_make_table()], [crit_table]
#' @export
#' @examples
#' set.seed(1)
#' s <- 4e-5
#' x <- c(rnorm(6, 1.5180, s), rnorm(5, 1.5180 + 5 * s, s))
#' res <- skm2(x)
#' res$groups
#' res$tests
#' skm2(x, alpha = 0.05)$groups
#' skm2(x, table = balpha_1997)$groups   # original 1997 critical values
skm2 <- function(x, sigma = 4e-5, alpha = 0.01, nsim = 10000,
                 table = skm2_table()) {
  stopifnot(is.numeric(x), !anyNA(x), length(sigma) == 1, sigma > 0,
            length(alpha) == 1)
  k <- length(x)
  if (k <= 1L)
    return(list(groups = rep(1L, k), n_groups = as.integer(k > 0),
                tests = data.frame()))

  ord  <- order(x)
  xs   <- x[ord]
  leaf <- integer(k)
  n_groups <- 0L
  tests <- list()

  recurse <- function(lo, hi, depth) {
    n <- hi - lo + 1L
    if (n >= 2L) {
      st   <- skm2_lambda(xs[lo:hi], sigma)
      crit <- skm2_crit(n, alpha, nsim, table)
      did_split <- st$lambda > crit
      tests[[length(tests) + 1L]] <<- data.frame(
        depth = depth, from = lo, to = hi, n = n,
        lambda = st$lambda, crit = crit,
        split_after = if (did_split) lo + st$split - 1L else NA_integer_,
        split = did_split)
      if (did_split) {
        recurse(lo, lo + st$split - 1L, depth + 1L)
        recurse(lo + st$split, hi, depth + 1L)
        return(invisible(NULL))
      }
    }
    n_groups <<- n_groups + 1L
    leaf[lo:hi] <<- n_groups
    invisible(NULL)
  }
  recurse(1L, k, 0L)

  groups <- integer(k)
  groups[ord] <- leaf
  list(groups = groups, n_groups = n_groups,
       tests = do.call(rbind, tests))
}
