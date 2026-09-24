#' Nodes of the SKM2 splitting tree
#'
#' Rebuilds the full splitting tree from the tests recorded by `skm2()`.
#' Groups of size one are never tested, so they have no row in `tests`;
#' they appear here as untested leaves.
#'
#' @param object An `skm2` object.
#'
#' @return A data frame with one row per node, in pre-order (a parent comes
#'   before its children and a left child before its right). Columns are
#'   `id`, `parent` (`NA` for the root), `from` and `to` (positions in the
#'   sorted data), `n`, `depth`, `tested`, `lambda`, `crit`, `split`,
#'   `isLeft` (whether the node is the lower of two children) and `group`
#'   (the group number for leaves, `NA` otherwise). The data frame has zero
#'   rows if there are no observations.
#'
#' @noRd
skm2Tree = function(object) {
  k = length(object$x)
  if (k == 0L) {
    return(data.frame(
      id = integer(0), parent = integer(0), from = integer(0),
      to = integer(0), n = integer(0), depth = integer(0),
      tested = logical(0), lambda = numeric(0), crit = numeric(0),
      split = logical(0), isLeft = logical(0), group = integer(0)
    ))
  }

  tests = object$tests
  if (nrow(tests) == 0L) {
    tests = data.frame(
      from = integer(0), to = integer(0), splitAfter = integer(0),
      split = logical(0), lambda = numeric(0), crit = numeric(0)
    )
  }

  nodes = do.call(rbind, treeNodes(1L, k, 0L, TRUE, tests))
  nodes$id = seq_len(nrow(nodes))
  nodes$parent = treeParents(nodes$depth)
  nodes$group = NA_integer_
  isLeaf = !nodes$split
  nodes$group[isLeaf] = seq_len(sum(isLeaf))
  rownames(nodes) = NULL
  nodes[c(
    "id", "parent", "from", "to", "n", "depth", "tested", "lambda",
    "crit", "split", "isLeft", "group"
  )]
}

#' Recursively list tree nodes in pre-order
#'
#' @param from,to Positions in the sorted data bounding the node.
#' @param depth Depth of the node.
#' @param isLeft Is this the lower of two children? `TRUE` for the root.
#' @param tests The `tests` data frame from an `skm2` object.
#'
#' @return A list of one-row data frames.
#'
#' @noRd
treeNodes = function(from, to, depth, isLeft, tests) {
  hit = which(tests$from == from & tests$to == to)
  tested = length(hit) == 1L

  lambda = NA_real_
  crit = NA_real_
  didSplit = FALSE
  if (tested) {
    lambda = tests$lambda[hit]
    crit = tests$crit[hit]
    didSplit = tests$split[hit]
  }

  node = data.frame(
    from = from, to = to, n = to - from + 1L, depth = depth,
    tested = tested, lambda = lambda, crit = crit, split = didSplit,
    isLeft = isLeft
  )
  if (!didSplit) {
    return(list(node))
  }

  splitAfter = tests$splitAfter[hit]
  c(
    list(node),
    treeNodes(from, splitAfter, depth + 1L, TRUE, tests),
    treeNodes(splitAfter + 1L, to, depth + 1L, FALSE, tests)
  )
}

#' Parent of each node in a pre-order listing
#'
#' In pre-order the parent of a node is the nearest earlier node one level
#' up.
#'
#' @param depth Integer vector of node depths in pre-order.
#'
#' @return Integer vector of parent row numbers, `NA` for the root.
#'
#' @noRd
treeParents = function(depth) {
  parent = rep(NA_integer_, length(depth))
  for (i in seq_along(depth)) {
    if (depth[i] > 0L) {
      earlier = which(depth[seq_len(i - 1L)] == depth[i] - 1L)
      parent[i] = max(earlier)
    }
  }
  parent
}
