#' skm2: Divisive grouping of glass refractive indices
#'
#' Implements the SKM2 algorithm of Triggs et al. (1997). The main functions
#' are [skm2()], which groups a set of refractive indices, and
#' [skm2_table()], which returns (or regenerates) the table of critical
#' values. The built-in tables are [crit_table] and [balpha_1997].
#'
#' @references Triggs, C.M., Curran, J.M., Buckleton, J.S. and Walsh, K.A.J.
#'   (1997) The grouping problem in forensic glass analysis: a divisive
#'   approach. *Forensic Science International*, **85**, 1--14.
#'
#'   Scott, A.J. and Knott, M. (1974) A cluster analysis method for grouping
#'   means in the analysis of variance. *Biometrics*, **30**, 507--512.
#'
#' @importFrom stats rnorm qchisq
#' @keywords internal
"_PACKAGE"
