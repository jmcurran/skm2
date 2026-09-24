#' Regenerate the table of SKM2 critical values
#'
#' Simulates the critical values \eqn{\lambda^*(\alpha; k)} as described in
#' Section 2 of Triggs et al. (1997): `nsim` samples of size \eqn{k} are
#' drawn from a standard normal distribution, \eqn{\lambda^*} is computed for
#' each, and the critical value is the \eqn{(n_{sim}\alpha)}-th largest.
#'
#' For \eqn{k = 2} the distribution is known exactly:
#' \eqn{\lambda^* = \pi/(2(\pi - 2)) \chi^2_1}, and this is used when
#' `exact2 = TRUE`.
#'
#' Each value of \eqn{k} gets its own L'Ecuyer-CMRG random number stream,
#' derived from `seed`, so the result for a given `seed` is the same whatever
#' the number of cores. The caller's random number generator state is
#' restored afterwards. In parallel runs the values of \eqn{k} are sent to
#' the workers in batches, largest first, since they take longest.
#'
#' @param k Integer vector of sample sizes (the original table is `2:99`).
#' @param alpha Numeric vector of test sizes; these become the columns.
#' @param nsim Number of simulated samples per value of `k`. The original
#'   table used 10,000.
#' @param seed Optional random number seed, for reproducibility.
#' @param exact2 Use the exact values for \eqn{k = 2}?
#' @param cores Number of worker processes; defaults to [skm2Cores()].
#'   Small jobs are always run serially, since starting workers would take
#'   longer than the simulation. Parallel runs use [parallel::makeCluster()],
#'   which works on all platforms.
#' @param progress Show a progress bar? Defaults to [interactive()]. Uses
#'   the 'cli' package (with an estimated time remaining) if it is
#'   installed, and [utils::txtProgressBar()] otherwise. Progress is
#'   measured in simulated values, so it reflects the time taken by each
#'   \eqn{k} rather than the number of \eqn{k} completed.
#'
#' @return A numeric matrix with rows named by `k` and columns by `alpha`,
#'   in the same layout as [critTable], so it can be passed to the `table`
#'   argument of [skm2()]. Attributes `lower` and `upper` hold approximate
#'   95% Monte Carlo intervals for each entry, `nsim` records the number of
#'   simulations and `seed` the seed used.
#'
#' @seealso [skm2Table()] to regenerate and save the default table,
#'   [critTable], [balpha1997], [skm2Cores()]
#' @export
#' @examples
#' tab = skm2MakeTable(k = 2:6, nsim = 2000, seed = 1, progress = FALSE)
#' tab
#' attr(tab, "upper") - attr(tab, "lower")
#'
#' if (interactive()) {
#'   ## Full table with 10 times the original simulation effort
#'   tab = skm2MakeTable(nsim = 1e5, seed = 1997)
#' }
skm2MakeTable = function(k = 2:99, alpha = c(0.1, 0.05, 0.01), nsim = 1e5,
                         seed = NULL, exact2 = TRUE, cores = skm2Cores(),
                         progress = interactive()) {
  k = as.integer(k)
  stopifnot(
    length(k) >= 1, all(k >= 2),
    all(alpha > 0 & alpha < 1), nsim * min(alpha) >= 1
  )

  if (is.null(seed)) {
    seed = sample.int(.Machine$integer.max, 1L)
  }
  restoreRng = saveRngState()
  on.exit(restoreRng(), add = TRUE)

  streams = makeRngStreams(seed, length(k))
  tasks = Map(function(kk, s) {
    list(k = kk, stream = s)
  }, k, streams)

  isExact = exact2 & k == 2L
  weights = ifelse(isExact, 0, k)
  cores = max(1L, min(as.integer(cores), length(k)))
  if (nsim * sum(weights) < 2e7) {
    cores = 1L
  }

  bar = makeProgress(
    sum(weights), progress && sum(weights) > 0,
    sprintf("Simulating %d table rows", length(k))
  )
  on.exit(bar$close(), add = TRUE)

  if (cores > 1L) {
    results = runTasksParallel(tasks, weights, cores, alpha, nsim, exact2, bar)
  } else {
    results = runTasksSerial(tasks, weights, alpha, nsim, exact2, bar)
  }

  tab = collectTable(results, k, alpha)
  attr(tab, "nsim") = nsim
  attr(tab, "seed") = seed
  tab
}
