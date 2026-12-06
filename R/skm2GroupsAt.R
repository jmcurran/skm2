#' Groups at a given sigma from a sensitivity analysis
#'
#' Reads the grouping at one value of \eqn{\sigma} off the full splitting
#' tree held by an `skm2Sensitivity` object, without regrouping. The result
#' is identical to `skm2(x, sigma, alpha)$groups`.
#'
#' @param object An object of class `skm2Sensitivity`, from
#'   [skm2Sensitivity()].
#' @param sigma A single measurement standard deviation.
#' @param alpha The test size; one of `object$alpha`. Needed only when the
#'   object holds several levels.
#'
#' @return An integer group label for each fragment, in the input order,
#'   with groups numbered in increasing refractive index.
#'
#' @seealso [skm2Sensitivity()], [skm2()]
#' @export
#' @examples
#' x = c(1.51800, 1.51801, 1.51803, 1.51830, 1.51832, 1.51833)
#' sens = skm2Sensitivity(x, alpha = 0.05, table = balpha1997)
#' skm2GroupsAt(sens, 4e-5)
#' skm2GroupsAt(sens, 2e-4)
skm2GroupsAt = function(object, sigma, alpha = NULL) {
  stopifnot(
    inherits(object, "skm2Sensitivity"), is.numeric(sigma),
    length(sigma) == 1L, !is.na(sigma), sigma > 0
  )
  alpha = chooseAlpha(object, alpha)

  n = length(object$x)
  if (n == 0L) {
    return(integer(0))
  }
  nodes = object$nodes[object$nodes$alpha == alpha, ]
  ## A group is split when sigma is below its effective threshold; the
  ## splits mark the boundaries between groups in sorted order
  cuts = nodes$splitAfter[sigma < nodes$sigmaEff]
  boundary = integer(n)
  boundary[cuts + 1L] = 1L
  leaf = 1L + cumsum(boundary)

  groups = integer(n)
  groups[order(object$x)] = leaf
  groups
}

#' Check or choose a level in an skm2Sensitivity object
#'
#' @param object An `skm2Sensitivity` object.
#' @param alpha A level, or `NULL` to use the object's only level.
#'
#' @return A single level that is in `object$alpha`.
#'
#' @noRd
chooseAlpha = function(object, alpha) {
  if (is.null(alpha)) {
    if (length(object$alpha) > 1L) {
      stop(
        "The object has several levels; choose one with `alpha`.",
        call. = FALSE
      )
    }
    return(object$alpha)
  }
  hit = which(abs(object$alpha - alpha) < 1e-12)
  if (length(alpha) != 1L || length(hit) != 1L) {
    stop(
      "`alpha` must be one of ", paste(object$alpha, collapse = ", "), ".",
      call. = FALSE
    )
  }
  object$alpha[hit]
}
