#' The full SKM2 splitting tree
#'
#' Splits the sorted values at the maximum of the between-group sum of
#' squares, as `skm2()` does, but without testing: every group of two or
#' more is split, down to single fragments. The split points do not depend
#' on sigma or alpha, so every grouping `skm2()` can produce is a pruning of
#' this tree.
#'
#' The tree is built with an explicit stack rather than recursion, so that
#' long chains of splits cannot exhaust the R stack.
#'
#' @param xs A numeric vector sorted into ascending order.
#'
#' @return A data frame with one row per internal node (a group of two or
#'   more), in pre-order: `id`, `parent` (`NA` for the root), `depth`, `from`
#'   and `to` (positions in `xs`), `k` (the size of the group), `B0` (the
#'   maximum between-group sum of squares) and `splitAfter` (the position
#'   after which the group is split). There are `length(xs) - 1` rows.
#'
#' @noRd
fullTree = function(xs) {
  n = length(xs)
  m = max(0L, n - 1L)
  parent = integer(m)
  depth = integer(m)
  from = integer(m)
  to = integer(m)
  b0 = numeric(m)
  splitAfter = integer(m)

  ## Each stack entry is c(from, to, depth, parent); the right child is
  ## pushed first so that the left is visited first (pre-order).
  stack = list()
  if (n >= 2L) {
    stack = list(c(1L, n, 0L, NA_integer_))
  }
  id = 0L
  while (length(stack) > 0L) {
    top = stack[[length(stack)]]
    stack[[length(stack)]] = NULL
    lo = top[1]
    hi = top[2]
    if (hi - lo < 1L) {
      next
    }

    id = id + 1L
    b = skm2B0(xs[lo:hi])
    cut = lo + b$split - 1L
    from[id] = lo
    to[id] = hi
    depth[id] = top[3]
    parent[id] = top[4]
    b0[id] = b$b0
    splitAfter[id] = cut

    stack[[length(stack) + 1L]] = c(cut + 1L, hi, top[3] + 1L, id)
    stack[[length(stack) + 1L]] = c(lo, cut, top[3] + 1L, id)
  }

  data.frame(
    id = seq_len(m), parent = parent, depth = depth, from = from, to = to,
    k = to - from + 1L, B0 = b0, splitAfter = splitAfter
  )
}
