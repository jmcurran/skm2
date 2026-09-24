#' Compute one row of the critical value table
#'
#' Uses the exact distribution for k = 2 when `exact2` is `TRUE`; otherwise
#' switches to the task's own random number stream and simulates. This is
#' shipped to parallel workers, so the simulation functions are passed in
#' as arguments rather than looked up in the package namespace.
#'
#' @param task A list with elements `k` and `stream`.
#' @param alpha Vector of test sizes.
#' @param nsim Number of simulations.
#' @param exact2 Use the exact values for k = 2?
#' @param simulate,quantiles The functions `simulateLambda()` and
#'   `lambdaQuantiles()`.
#'
#' @return A list with `crit`, `lower` and `upper`.
#'
#' @importFrom stats qchisq
#' @noRd
runTableTask = function(task, alpha, nsim, exact2, simulate, quantiles) {
  if (exact2 && task$k == 2L) {
    v = pi / (2 * (pi - 2)) * qchisq(1 - alpha, 1)
    return(list(crit = v, lower = v, upper = v))
  }
  assign(".Random.seed", task$stream, envir = globalenv())
  quantiles(simulate(task$k, nsim), alpha)
}

#' Detach a function from the package namespace
#'
#' Gives a copy of `f` the global environment as its enclosure, so that it
#' can be sent to a parallel worker that does not have the package
#' installed (for example under `devtools::load_all()`).
#'
#' @param f A function using only base R and default packages.
#'
#' @return The modified copy of `f`.
#'
#' @noRd
makePortable = function(f) {
  environment(f) = globalenv()
  f
}

#' Run table tasks serially
#'
#' @param tasks List of tasks, as for `runTableTask()`.
#' @param weights Work per task, for the progress bar.
#' @param alpha,nsim,exact2 As for `runTableTask()`.
#' @param bar A progress bar from `makeProgress()`.
#'
#' @return A list of results in the order of `tasks`.
#'
#' @noRd
runTasksSerial = function(tasks, weights, alpha, nsim, exact2, bar) {
  results = vector("list", length(tasks))
  for (i in seq_along(tasks)) {
    results[[i]] = runTableTask(
      tasks[[i]], alpha, nsim, exact2, simulateLambda, lambdaQuantiles
    )
    bar$tick(weights[i])
  }
  results
}

#' Run table tasks in parallel
#'
#' Sends tasks to `cores` workers in batches of one task per worker,
#' largest k first, so the batches are well balanced and the progress bar
#' can advance after each batch.
#'
#' @param tasks List of tasks, as for `runTableTask()`.
#' @param weights Work per task, for the progress bar.
#' @param alpha,nsim,exact2 As for `runTableTask()`.
#' @param bar A progress bar from `makeProgress()`.
#' @param cores Number of worker processes.
#'
#' @return A list of results in the order of `tasks`.
#'
#' @importFrom parallel makeCluster stopCluster parLapply
#' @noRd
runTasksParallel = function(tasks, weights, cores, alpha, nsim, exact2,
                            bar) {
  cl = makeCluster(cores)
  on.exit(stopCluster(cl), add = TRUE)

  taskFun = makePortable(runTableTask)
  simFun = makePortable(simulateLambda)
  quantFun = makePortable(lambdaQuantiles)

  results = vector("list", length(tasks))
  kValues = vapply(tasks, `[[`, integer(1), "k")
  run = order(kValues, decreasing = TRUE)

  for (b in split(run, ceiling(seq_along(run) / cores))) {
    results[b] = parLapply(
      cl, tasks[b], taskFun,
      alpha = alpha, nsim = nsim, exact2 = exact2,
      simulate = simFun, quantiles = quantFun
    )
    bar$tick(sum(weights[b]))
  }
  results
}

#' Assemble task results into a table
#'
#' @param results List of results from `runTableTask()`.
#' @param k Sample sizes, in the order of `results`.
#' @param alpha Test sizes.
#'
#' @return A matrix of critical values with `lower` and `upper` attributes.
#'
#' @noRd
collectTable = function(results, k, alpha) {
  grab = function(what) {
    m = do.call(rbind, lapply(results, `[[`, what))
    dimnames(m) = list(as.character(k), as.character(alpha))
    m
  }
  tab = grab("crit")
  attr(tab, "lower") = grab("lower")
  attr(tab, "upper") = grab("upper")
  tab
}
