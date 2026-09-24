#' Horizontal layout of the splitting tree
#'
#' Places the tree nodes so that they, and as much of their labels as
#' possible, do not overlap. Each leaf starts at the mean position of its
#' fragments. Leaves closer than a minimum gap are moved apart by the least
#' amount (in the least-squares sense) that achieves it, so an uncrowded
#' tree is left exactly where it was. Each split node is then placed at the
#' mean of its two children weighted by their sizes, which is the mean of
#' its fragments whenever the leaves have not moved.
#'
#' Labels are then chosen node by node from the room to the next node or
#' vertical line on the right at the same level: the full two-line label,
#' `"n = 16"`, `"16"`, or nothing. The minimum gap between leaves is enough
#' for the shortest label, unless that would not fit across the plot.
#'
#' Must be called after `plot.new()`, since it measures text.
#'
#' @param nodes Node data frame from `skm2Tree()`.
#' @param pos Horizontal positions of the sorted fragments.
#' @param zeroWidth Width to use for the horizontal range if all fragments
#'   have the same position.
#' @param labels Label the nodes at all?
#' @param cex Character expansion for the labels.
#'
#' @return A list with `nodes`, which gains columns `dataX` (the mean
#'   position of the node's fragments), `xPos` (where the node is drawn)
#'   and `label` (`"full"`, `"short"`, `"tiny"` or `"none"`); and `xlim`,
#'   the horizontal limits of the plot.
#'
#' @importFrom graphics par strwidth
#' @noRd
treeLayout = function(nodes, pos, zeroWidth, labels, cex) {
  plotIn = par("pin")[1]
  nodeIn = treeNodeDiameter()
  nodes$dataX = vapply(seq_len(nrow(nodes)), function(i) {
    mean(pos[nodes$from[i]:nodes$to[i]])
  }, numeric(1))

  leaves = which(!nodes$split)
  gapIn = 1.3 * nodeIn
  if (labels) {
    tinyIn = max(strwidth(nodes$n[leaves], units = "inches", cex = cex))
    gapIn = max(gapIn, labelPadIn(nodeIn) + tinyIn)
  }
  ## Keep the leaves within the part of the plot that the data occupy
  gapIn = min(gapIn, plotIn / (1.6 * length(leaves)))

  ## Spreading the leaves widens the plot, which shrinks the gap in inches,
  ## so iterate until the limits settle
  xlim = treeXlim(pos, zeroWidth)
  for (iter in seq_len(10)) {
    unitsPerIn = 1.08 * diff(xlim) / plotIn
    leafX = spreadPositions(nodes$dataX[leaves], gapIn * unitsPerIn)
    newXlim = treeXlim(c(pos, leafX), zeroWidth)
    settled = all(abs(newXlim - xlim) <= 1e-3 * diff(xlim))
    xlim = newXlim
    if (settled) {
      break
    }
  }
  leafX = spreadPositions(
    nodes$dataX[leaves], gapIn * 1.08 * diff(xlim) / plotIn
  )

  nodes$xPos = NA_real_
  nodes$xPos[leaves] = leafX
  ## Children follow their parent in pre-order, so work backwards
  for (i in rev(which(nodes$split))) {
    kids = which(nodes$parent == i)
    nodes$xPos[i] = sum(nodes$n[kids] * nodes$xPos[kids]) / sum(nodes$n[kids])
  }

  nodes$label = "none"
  if (labels) {
    nodes$label = treeLabelTypes(nodes, xlim, cex, nodeIn)
  }
  list(nodes = nodes, xlim = xlim)
}

#' Horizontal limits for the tree plot
#'
#' Leaves room on the right for the labels of the rightmost nodes.
#'
#' @param x Horizontal positions that must be shown.
#' @param zeroWidth Width to use if all of `x` are equal.
#'
#' @return A length-2 numeric vector.
#'
#' @noRd
treeXlim = function(x, zeroWidth) {
  width = diff(range(x))
  if (width == 0) {
    width = zeroWidth
  }
  range(x) + c(-0.1, 0.35) * width
}

#' Diameter of a tree node
#'
#' Tree nodes are drawn with `pch = 21` and `cex = 1.5`; `pch = 21` has
#' diameter 0.75 * cex line heights.
#'
#' @return The diameter in inches.
#'
#' @importFrom graphics par
#' @noRd
treeNodeDiameter = function() {
  0.75 * 1.5 * par("cin")[2] * par("cex")
}

#' Space between a node's centre and the start of its label
#'
#' Labels are drawn with `pos = 4`, which offsets them by half a character
#' width; a little extra keeps them clear of the next node.
#'
#' @param nodeIn Node diameter in inches.
#'
#' @return A distance in inches.
#'
#' @importFrom graphics par
#' @noRd
labelPadIn = function(nodeIn) {
  nodeIn / 2 + 0.5 * par("cin")[1] * par("cex") + 0.05
}

#' Move sorted points apart by the least amount
#'
#' Finds the positions closest to `x` in the least-squares sense subject to
#' neighbouring points being at least `gap` apart. Subtracting
#' `(i - 1) * gap` from the i-th point turns the constraint into
#' monotonicity, so the answer is an isotonic regression.
#'
#' @param x Sorted positions.
#' @param gap Minimum distance between neighbours.
#'
#' @return The new positions, in the same order.
#'
#' @importFrom stats isoreg
#' @noRd
spreadPositions = function(x, gap) {
  if (length(x) < 2L) {
    return(x)
  }
  shift = (seq_along(x) - 1) * gap
  isoreg(seq_along(x), x - shift)$yf + shift
}

#' Choose how much of each node's label to draw
#'
#' A label is drawn to the right of its node, so the room for it is the
#' distance to the nearest thing on its right at the same level: another
#' node, or the dotted line down from a leaf higher up the tree. The
#' rightmost label may run a little into the right margin.
#'
#' @param nodes Node data frame with `xPos`.
#' @param xlim Horizontal limits of the plot.
#' @param cex Character expansion for the labels.
#' @param nodeIn Node diameter in inches.
#'
#' @return A character vector: `"full"`, `"short"`, `"tiny"` or `"none"`.
#'
#' @importFrom graphics par strwidth
#' @noRd
treeLabelTypes = function(nodes, xlim, cex, nodeIn) {
  inPerUnit = par("pin")[1] / (1.08 * diff(xlim))
  rightEdge = xlim[2] + 0.04 * diff(xlim) + 0.8 * par("mai")[4] / inPerUnit
  padIn = labelPadIn(nodeIn)

  types = character(nrow(nodes))
  for (i in seq_len(nrow(nodes))) {
    level = nodes$depth[i]
    blockers = nodes$xPos[
      nodes$depth == level | (!nodes$split & nodes$depth < level)
    ]
    blockers = blockers[blockers > nodes$xPos[i]]
    roomIn = (min(c(blockers, rightEdge)) - nodes$xPos[i]) * inPerUnit - padIn

    nText = paste0("n = ", nodes$n[i])
    fullIn = max(
      strwidth(nText, units = "inches", cex = cex),
      strwidth(nodeStatLabel(nodes[i, ]), units = "inches", cex = cex)
    )
    types[i] = "none"
    if (fullIn <= roomIn) {
      types[i] = "full"
    } else if (strwidth(nText, units = "inches", cex = cex) <= roomIn) {
      types[i] = "short"
    } else if (strwidth(nodes$n[i], units = "inches", cex = cex) <= roomIn) {
      types[i] = "tiny"
    }
  }
  types
}
