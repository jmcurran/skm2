#' How sensitive is an SKM2 grouping to sigma?
#'
#' Finds the number of groups [skm2()] gives for every value of the
#' measurement standard deviation \eqn{\sigma} at once.
#'
#' The split points do not depend on \eqn{\sigma}: each group is always split
#' where the between-group sum of squares \eqn{B_0} is largest. So the full
#' splitting tree, in which every group is split down to single fragments,
#' is the same for every \eqn{\sigma}, and \eqn{\sigma} only decides which
#' splits are accepted. A group of \eqn{k} fragments is split when
#' \deqn{\lambda^* = \frac{\pi B_0}{2(\pi - 2)\sigma^2} > \lambda^*(\alpha; k),}{lambda* = pi B0 / (2 (pi - 2) sigma^2) > lambdaCrit(alpha; k),}
#' that is, when \eqn{\sigma} is below
#' \deqn{\sigma_{crit} = \sqrt{\frac{\pi B_0}{2(\pi - 2)\lambda^*(\alpha; k)}}.}{sigmaCrit = sqrt(pi B0 / (2 (pi - 2) lambdaCrit(alpha; k))).}
#' A group is only tested if all the groups above it were split, so it is
#' split when \eqn{\sigma} is below its effective threshold
#' \eqn{\sigma_{eff}}, the smallest \eqn{\sigma_{crit}} of the group and the
#' groups above it. The number of groups is one more than the number of
#' groups with \eqn{\sigma_{eff} > \sigma}, a step function that decreases
#' as \eqn{\sigma} grows.
#'
#' Each \eqn{\sigma_{crit}} is adjusted by at most a few units in the last
#' place so that the test `sigma < sigmaCrit` gives exactly the same answer
#' as the test of \eqn{\lambda^*} that [skm2()] makes, even at the
#' boundaries between steps.
#'
#' A group whose values are all equal has \eqn{B_0 = 0}, so
#' \eqn{\sigma_{crit} = 0} and it is never split.
#'
#' @param x Numeric vector of refractive indices, or an `skm2` object from
#'   [skm2()], whose data (and `alpha`, unless `alpha` is given) are used.
#' @param alpha Size of each test. Can be a vector, such as
#'   `c(0.1, 0.05, 0.01)`, to compare levels.
#' @param nsim Number of simulations used when a critical value is not in
#'   `table`, as in [skm2()].
#' @param table Matrix of critical values, as in [skm2()].
#'
#' @return An object of class `skm2Sensitivity`: a list with components
#'   \describe{
#'     \item{`nodes`}{a data frame with one row per group of two or more
#'       fragments in the full splitting tree (in pre-order) and value of
#'       `alpha`: `alpha`, `id`, `parent` (`NA` for the root), `depth`,
#'       `from` and `to` (positions in the sorted data), the size `k`,
#'       `B0`, the critical value `lambdaCrit`, the threshold `sigmaCrit`,
#'       the effective threshold `sigmaEff` and `splitAfter`, the position
#'       after which the group splits.}
#'     \item{`steps`}{a data frame with one row per interval of \eqn{\sigma}
#'       over which the number of groups is constant: `alpha`, `sigmaLower`,
#'       `sigmaUpper` and `nGroups`. The intervals include their lower end
#'       but not their upper end, and run from 0 to `Inf`.}
#'     \item{`x`, `alpha`}{the data and levels used.}
#'   }
#'   There are [print()][print.skm2Sensitivity()] and
#'   [plot()][plot.skm2Sensitivity()] methods, and [skm2GroupsAt()] gives
#'   the groups at any \eqn{\sigma}.
#'
#' @seealso [skm2()], [skm2GroupsAt()], [plot.skm2Sensitivity()]
#' @export
#' @examples
#' set.seed(1)
#' s = 4e-5
#' x = c(rnorm(6, 1.5180, s), rnorm(5, 1.5180 + 5 * s, s))
#' sens = skm2Sensitivity(x, alpha = c(0.1, 0.05, 0.01))
#' sens
#' plot(sens)
#'
#' ## The same as skm2() at any sigma
#' skm2GroupsAt(sens, 2e-5, alpha = 0.01)
#' skm2(x, sigma = 2e-5)$groups
skm2Sensitivity = function(x, alpha = 0.01, nsim = 10000,
                           table = skm2Table()) {
  if (inherits(x, "skm2")) {
    if (missing(alpha)) {
      alpha = x$alpha
    }
    x = x$x
  }
  stopifnot(
    is.numeric(x), !anyNA(x), is.numeric(alpha), length(alpha) >= 1L,
    !anyNA(alpha), all(alpha > 0 & alpha < 1)
  )
  alpha = unique(alpha)

  xs = x[order(x)]
  tree = fullTree(xs)
  nodes = do.call(rbind, lapply(alpha, function(a) {
    sensitivityNodes(tree, a, nsim, table)
  }))
  steps = do.call(rbind, lapply(alpha, function(a) {
    sensitivitySteps(nodes[nodes$alpha == a, ], a, length(x))
  }))
  rownames(nodes) = NULL
  rownames(steps) = NULL

  structure(
    list(nodes = nodes, steps = steps, x = x, alpha = alpha),
    class = "skm2Sensitivity"
  )
}

#' Thresholds for each node of the full tree at one level
#'
#' @param tree Result of `fullTree()`.
#' @param alpha A single test size.
#' @param nsim,table As for `skm2()`.
#'
#' @return `tree` with columns `alpha`, `lambdaCrit`, `sigmaCrit` and
#'   `sigmaEff` added.
#'
#' @noRd
sensitivityNodes = function(tree, alpha, nsim, table) {
  ks = unique(tree$k)
  critK = vapply(ks, function(k) {
    lookupCrit(k, alpha, nsim, table)
  }, numeric(1))
  lambdaCrit = critK[match(tree$k, ks)]

  sigmaCrit = mapply(sigmaThreshold, tree$B0, lambdaCrit)
  sigmaEff = sigmaCrit
  ## Pre-order: every parent comes before its children
  for (i in seq_len(nrow(tree))) {
    p = tree$parent[i]
    if (!is.na(p)) {
      sigmaEff[i] = min(sigmaCrit[i], sigmaEff[p])
    }
  }

  data.frame(
    alpha = rep(alpha, nrow(tree)),
    tree[c("id", "parent", "depth", "from", "to", "k", "B0")],
    lambdaCrit = lambdaCrit, sigmaCrit = sigmaCrit, sigmaEff = sigmaEff,
    splitAfter = tree$splitAfter
  )
}

#' The sigma below which a group is split
#'
#' Solves lambda*(sigma) = crit, then moves the answer by single units in
#' the last place until it is the smallest double s with
#' `lambdaFromB0(b0, s) <= crit`. lambda* computed in floating point never
#' increases as sigma grows, so `sigma < s` holds exactly when
#' `lambdaFromB0(b0, sigma) > crit`, the test `skm2()` makes.
#'
#' @param b0 Between-group sum of squares.
#' @param crit Critical value of lambda*.
#'
#' @return The threshold; 0 if `b0` is 0.
#'
#' @noRd
sigmaThreshold = function(b0, crit) {
  if (b0 <= 0) {
    return(0)
  }
  s = sqrt(pi * b0 / (2 * (pi - 2) * crit))
  while (lambdaFromB0(b0, s) > crit) {
    s = nextDouble(s, up = TRUE)
  }
  repeat {
    down = nextDouble(s, up = FALSE)
    if (lambdaFromB0(b0, down) > crit) {
      break
    }
    s = down
  }
  s
}

#' The next double above or below a positive number
#'
#' @param s A positive, finite, normal double.
#' @param up Step up (`TRUE`) or down?
#'
#' @return The adjacent representable double.
#'
#' @noRd
nextDouble = function(s, up) {
  e = floor(log2(s))
  ## log2() can be off by one next to a power of two
  if (2^e > s) {
    e = e - 1
  }
  if (2^(e + 1) <= s) {
    e = e + 1
  }
  ulp = 2^(e - 52)
  if (up) {
    return(s + ulp)
  }
  if (s == 2^e) {
    ulp = ulp / 2
  }
  s - ulp
}

#' Number of groups on each interval of sigma
#'
#' @param nodes Rows of `sensitivityNodes()` for one level.
#' @param alpha That level.
#' @param n Number of fragments.
#'
#' @return A data frame with columns `alpha`, `sigmaLower`, `sigmaUpper`
#'   and `nGroups`, one row per interval, from 0 to `Inf`.
#'
#' @noRd
sensitivitySteps = function(nodes, alpha, n) {
  eff = nodes$sigmaEff
  cuts = sort(unique(eff[eff > 0]))
  lower = c(0, cuts)
  ## On [lower, upper) the groups split are those with sigmaEff > lower,
  ## or for the first interval sigmaEff > 0
  nGroups = vapply(lower, function(s) {
    sum(eff > s)
  }, integer(1)) + as.integer(n > 0L)
  data.frame(
    alpha = rep(alpha, length(lower)), sigmaLower = lower,
    sigmaUpper = c(cuts, Inf), nGroups = nGroups
  )
}
