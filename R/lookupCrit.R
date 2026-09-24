#' Look up a critical value
#'
#' Returns the critical value for sample size `k` and test size `alpha` from
#' `table`. If `k` or `alpha` is not in the table the value is simulated
#' with `simulateCritical()` and cached for the session.
#'
#' @param k Sample size.
#' @param alpha Test size.
#' @param nsim Number of simulations if the value must be simulated.
#' @param table Critical value table with rows named by k and columns by
#'   alpha.
#'
#' @return A single critical value.
#'
#' @noRd
lookupCrit = function(k, alpha, nsim, table) {
  col = which(abs(as.numeric(colnames(table)) - alpha) < 1e-12)
  row = match(as.character(k), rownames(table))
  if (length(col) == 1L && !is.na(row)) {
    return(unname(table[row, col]))
  }

  key = paste("sim", k, alpha, nsim, sep = "_")
  if (is.null(skm2Cache[[key]])) {
    message(sprintf(
      "Simulating critical value for k = %d, alpha = %g", k, alpha
    ))
    skm2Cache[[key]] = simulateCritical(k, alpha, nsim)
  }
  skm2Cache[[key]]
}
