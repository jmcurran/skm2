#' Original SKM2 critical values (1997)
#'
#' The critical values \eqn{\lambda^*(\alpha; k)} used by the original C
#' implementation of SKM2 (the `Balpha` array in `group.c`), for
#' \eqn{k = 2, \ldots, 99}. Rows 2--20 are Table 1 of Triggs et al. (1997).
#'
#' They were simulated with 10,000 samples per \eqn{k} and appear to be
#' 1--5% higher than values obtained with a modern random number generator,
#' so the test they give is slightly conservative. They are kept for
#' reference and reproducibility; [skm2()] uses [crit_table] by default.
#'
#' @format A numeric matrix with 98 rows named by \eqn{k} (`"2"` to `"99"`)
#'   and 3 columns named by \eqn{\alpha} (`"0.1"`, `"0.05"`, `"0.01"`).
#' @source Triggs, C.M., Curran, J.M., Buckleton, J.S. and Walsh, K.A.J.
#'   (1997) The grouping problem in forensic glass analysis: a divisive
#'   approach. *Forensic Science International*, **85**, 1--14.
#' @seealso [crit_table], [skm2_table()]
#' @docType data
#' @keywords datasets
#' @name balpha_1997
#' @usage balpha_1997
NULL

#' SKM2 critical values
#'
#' The built-in table of critical values \eqn{\lambda^*(\alpha; k)} used by
#' [skm2()], for \eqn{k = 2, \ldots, 99}. It was produced by
#' [skm2_make_table()] with 1,000,000 simulations per \eqn{k} and the exact
#' values for \eqn{k = 2}; the script is `data-raw/crit_table.R` in the
#' package sources.
#'
#' If this data set is missing from an installation, [skm2_table()] offers
#' to regenerate it and saves the result in the user's data directory.
#'
#' @format A numeric matrix with rows named by \eqn{k} and columns named by
#'   \eqn{\alpha}. Attributes `lower` and `upper` give approximate 95% Monte
#'   Carlo intervals and `nsim` the number of simulations.
#' @seealso [balpha_1997], [skm2_table()], [skm2_make_table()]
#' @docType data
#' @keywords datasets
#' @name crit_table
#' @usage crit_table
NULL
