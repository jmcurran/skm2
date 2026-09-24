#' Save the random number generator state
#'
#' Records the current RNG kind and `.Random.seed` and returns a function
#' that restores them. R keeps its RNG state only in `.Random.seed` in the
#' global environment, so restoring the caller's state necessarily writes
#' there; nothing else is written.
#'
#' @return A function with no arguments that restores the saved state.
#'
#' @noRd
saveRngState = function() {
  globalEnv = globalenv()
  hadSeed = exists(".Random.seed", envir = globalEnv, inherits = FALSE)
  oldSeed = NULL
  if (hadSeed) {
    oldSeed = get(".Random.seed", envir = globalEnv)
  }
  oldKind = RNGkind()

  function() {
    suppressWarnings(RNGkind(oldKind[1], oldKind[2], oldKind[3]))
    if (hadSeed) {
      assign(".Random.seed", oldSeed, envir = globalEnv)
    } else if (exists(".Random.seed", envir = globalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = globalEnv)
    }
    invisible(NULL)
  }
}

#' Create independent random number streams
#'
#' Sets the L'Ecuyer-CMRG generator from `seed` and returns `n` successive
#' streams. Call `saveRngState()` first, since this changes the RNG state.
#'
#' @param seed Integer seed.
#' @param n Number of streams.
#'
#' @return A list of `n` L'Ecuyer-CMRG seeds.
#'
#' @importFrom parallel nextRNGStream
#' @noRd
makeRngStreams = function(seed, n) {
  RNGkind("L'Ecuyer-CMRG")
  set.seed(seed)
  s = get(".Random.seed", envir = globalenv())
  streams = vector("list", n)
  for (i in seq_len(n)) {
    s = nextRNGStream(s)
    streams[[i]] = s
  }
  streams
}
