#' Plot the SKM2 splitting tree
#'
#' Draws the splitting tree above a strip showing the fragments. Each node is
#' placed at the mean of its fragments and joined to its two subgroups when
#' it was split. Tested nodes are labelled with the number of fragments and
#' \eqn{\lambda^*} compared with its critical value. The fragments are drawn
#' along the bottom, coloured by group, with a bracket marking each group's
#' range. With `pointLabels = TRUE` each fragment is drawn as a numbered
#' node, the number being its position in sorted order.
#'
#' Crowded plots are laid out to avoid overlaps. Leaves that would be too
#' close are moved apart by the least amount needed and joined to their
#' group's bracket by a dotted line. Node labels are shortened to
#' \eqn{n}, or left out, where there is no room for them (the full details
#' are always available from [print()][print.skm2()]). Numbered fragments
#' that would overlap are stacked, and group labels are shortened to the
#' group number and stacked when they would collide.
#'
#' @param x An object of class `skm2`, as returned by [skm2()].
#' @param scale Horizontal scale: `"ri"` places fragments at their refractive
#'   indices, `"rank"` spaces them evenly in sorted order. `"rank"` is easier
#'   to read when some fragments are much closer together than others.
#' @param labels Label the nodes with \eqn{n} and \eqn{\lambda^*}?
#' @param pointLabels Draw each fragment as a node labelled with its
#'   position in sorted order (1 for the smallest refractive index)? The
#'   nodes are sized to fit, so this works best with `scale = "rank"`.
#' @param col Colours for the groups, recycled if necessary. Defaults to
#'   [skm2Palette()], which gives neighbouring groups clearly different
#'   colours.
#' @param main Plot title.
#' @param cex Character expansion for the node labels.
#' @param ... Further graphical parameters passed to [graphics::plot.window()].
#'
#' @return `x`, invisibly.
#'
#' @seealso [skm2()], [print.skm2()]
#' @importFrom graphics plot.new plot.window segments points text axis title
#' @importFrom grDevices col2rgb
#' @export
#' @examples
#' x = c(1.51800, 1.51801, 1.51803, 1.51830, 1.51832, 1.51833)
#' res = skm2(x, table = balpha1997)
#' plot(res)
#' plot(res, scale = "rank")
#' plot(res, scale = "rank", pointLabels = TRUE)
plot.skm2 = function(x, scale = c("ri", "rank"), labels = TRUE,
                     pointLabels = FALSE, col = NULL,
                     main = "SKM2 splitting tree", cex = 0.75, ...) {
  scale = match.arg(scale)
  k = length(x$x)
  if (k == 0L) {
    stop("There are no fragments to plot.", call. = FALSE)
  }

  nodes = skm2Tree(x)
  pos = sort(x$x)
  xlab = "Refractive index"
  zeroWidth = 1e-4
  if (scale == "rank") {
    pos = seq_len(k)
    xlab = "Rank of refractive index"
    zeroWidth = 1
  }

  if (is.null(col)) {
    col = skm2Palette(x$nGroups)
  }
  col = rep_len(col, x$nGroups)

  plot.new()
  tree = treeLayout(nodes, pos, zeroWidth, labels, cex)
  nodes = tree$nodes
  nodes$yPos = -nodes$depth
  stripY = -(max(nodes$depth) + 1)
  strip = stripLayout(pos, tree$xlim, stripY, pointLabels, nodes)
  plot.window(xlim = tree$xlim, ylim = c(strip$bottom, 0.5), ...)
  drawTreeEdges(nodes, strip$bracketY)
  drawStrip(nodes, pos, col, strip)
  drawTreeNodes(nodes, col, cex)

  axis(1)
  title(main = main, xlab = xlab)
  invisible(x)
}

#' Draw the edges of the splitting tree
#'
#' Split nodes are joined to their children with elbow connectors; leaves
#' are joined to their group's bracket with a dotted line, which bends
#' just above the brackets if the leaf has been moved away from its
#' fragments.
#'
#' @param nodes Node data frame from `treeLayout()` with `yPos`.
#' @param bracketY Vertical position of the group brackets.
#'
#' @return `NULL`, invisibly.
#'
#' @noRd
drawTreeEdges = function(nodes, bracketY) {
  for (i in which(nodes$split)) {
    kids = which(nodes$parent == i)
    yMid = nodes$yPos[i] - 0.5
    segments(nodes$xPos[i], nodes$yPos[i], nodes$xPos[i], yMid)
    segments(min(nodes$xPos[kids]), yMid, max(nodes$xPos[kids]), yMid)
    segments(nodes$xPos[kids], yMid, nodes$xPos[kids], nodes$yPos[kids])
  }

  leaves = which(!nodes$split)
  bendY = bracketY + 0.3
  segments(
    nodes$xPos[leaves], nodes$yPos[leaves],
    nodes$xPos[leaves], bendY,
    lty = 3, col = "grey50"
  )
  segments(
    nodes$xPos[leaves], bendY, nodes$dataX[leaves], bracketY,
    lty = 3, col = "grey50"
  )
  invisible(NULL)
}

#' Draw the fragment strip with group brackets
#'
#' @param nodes Node data frame from `treeLayout()`.
#' @param pos Horizontal positions of the sorted fragments.
#' @param col Group colours.
#' @param strip Layout from `stripLayout()`.
#'
#' @return `NULL`, invisibly.
#'
#' @noRd
drawStrip = function(nodes, pos, col, strip) {
  leaves = which(!nodes$split)
  for (i in leaves) {
    g = nodes$group[i]
    obs = nodes$from[i]:nodes$to[i]
    p = pos[obs]
    y = strip$y[obs]
    segments(min(p), strip$bracketY, max(p), strip$bracketY,
      col = col[g], lwd = 2
    )
    segments(
      range(p), strip$bracketY, range(p), strip$bracketY - 0.1,
      col = col[g], lwd = 2
    )
    if (strip$numbered) {
      points(p, y, pch = 21, bg = col[g], cex = strip$cex)
      text(
        p, y, obs,
        cex = strip$cex * 0.72 / max(2L, nchar(length(pos))),
        col = inkOn(col[g]), font = 2
      )
    } else {
      points(p, y, pch = 19, col = col[g])
    }
  }
  groupLabels = strip$groupLabels
  text(
    groupLabels$x, groupLabels$y, groupLabels$text,
    pos = 1, cex = 0.8, col = col[groupLabels$group]
  )
  invisible(NULL)
}

#' Layout of the fragment strip
#'
#' Plain points sit in a single row. Numbered nodes are dodged so that no
#' two overlap: each node goes in the first row, counting down from the
#' top, in which it clears the previous node by a full diameter, so tied
#' or close values stack vertically. Node size is chosen as the largest
#' (up to `cex = 3.5`) that fits in one row; if that is too small to read
#' (below `cex = 2.4`), two and then three rows are tried, and failing
#' that the nodes get the largest size that fits in three rows, or
#' `cex = 1` with as many rows as needed.
#'
#' Group labels go below the strip, centred on their groups. If
#' `"Group g"` labels would collide they are shortened to `"g"`, and any
#' that still collide are stacked in extra rows.
#'
#' Must be called after `plot.new()` and before `plot.window()`, as the
#' lower limit of the plot depends on the number of rows.
#'
#' @param pos Horizontal positions of the sorted fragments.
#' @param xlim Horizontal limits of the plot.
#' @param stripY Vertical position of the (top row of the) strip.
#' @param numbered Draw numbered nodes?
#' @param nodes Node data frame from `treeLayout()`.
#'
#' @return A list with `numbered`, the node size `cex`, the vertical
#'   position `y` of each fragment, `bracketY` for the group brackets,
#'   `groupLabels` (a data frame with `x`, `y`, `text` and `group`) and
#'   `bottom`, the lower limit of the plot.
#'
#' @importFrom graphics par
#' @noRd
stripLayout = function(pos, xlim, stripY, numbered, nodes) {
  k = length(pos)
  pin = par("pin")
  lineIn = par("cin")[2] * par("cex")
  ## The default axis style extends the range by 4% on each side
  inPerUnit = pin[1] / (1.08 * diff(xlim))

  cex = 1
  rows = rep(1L, k)
  diamIn = 0
  if (numbered) {
    posIn = (pos - min(pos)) * inPerUnit
    ## pch 21 has diameter 0.75 * cex line heights
    diameter = function(cex) {
      0.75 * cex * lineIn
    }
    cex = nodeCex(posIn, diameter)
    diamIn = diameter(cex)
    rows = dodgeRows(posIn, 1.02 * diamIn)
  }

  leaves = nodes[!nodes$split, ]
  labels = groupLabelLayout(leaves$dataX * inPerUnit, leaves$group)
  labelLineIn = 1.1 * 0.8 * lineIn

  ## Enlarge the plot downwards to make room for extra rows. Plain points
  ## and one row of labels fit in the base; numbered nodes need the lower
  ## half of the top row, any further rows, and a row of labels below them.
  top = 0.5
  base = top - (stripY - 0.45)
  extraIn = (max(labels$row) - 1L) * labelLineIn
  if (numbered) {
    base = top - (stripY - 0.1)
    extraIn = extraIn + labelLineIn +
      diamIn * (0.5 + 1.05 * (max(rows) - 1L))
  }
  span = base / (1 - min(0.6, 1.08 * extraIn / pin[2]))
  unitsPerIn = 1.08 * span / pin[2]

  y = rep(stripY, k)
  bracketY = stripY + 0.3
  labelY = stripY - 0.1
  if (numbered) {
    radius = 0.5 * diamIn * unitsPerIn
    y = stripY - (rows - 1L) * 1.05 * diamIn * unitsPerIn
    bracketY = stripY + radius + 0.15
    labelY = min(y) - radius
  }

  list(
    numbered = numbered, cex = cex, y = y, bracketY = bracketY,
    groupLabels = data.frame(
      x = leaves$dataX,
      y = labelY - (labels$row - 1L) * labelLineIn * unitsPerIn,
      text = labels$text, group = leaves$group
    ),
    bottom = top - span
  )
}

#' Text and rows for the group labels
#'
#' @param centreIn Horizontal centres of the groups, in inches.
#' @param group Group numbers.
#'
#' @return A list with the label `text` and the `row` (from 1) for each
#'   group.
#'
#' @importFrom graphics strwidth
#' @noRd
groupLabelLayout = function(centreIn, group) {
  text = paste("Group", group)
  gap = max(strwidth(text, units = "inches", cex = 0.8)) + 0.1
  rows = dodgeRows(centreIn, gap)
  if (max(rows) > 1L) {
    text = as.character(group)
    gap = max(strwidth(text, units = "inches", cex = 0.8)) + 0.1
    rows = dodgeRows(centreIn, gap)
  }
  list(text = text, row = rows)
}

#' Choose the size of numbered fragment nodes
#'
#' @param posIn Sorted horizontal positions, in inches.
#' @param diameter Function giving the node diameter in inches for a
#'   `cex`.
#' @param readable Smallest `cex` that is comfortable to read.
#' @param maxRows Most rows to use before falling back to `cex = 1`.
#'
#' @return A `cex` between 1 and 3.5.
#'
#' @noRd
nodeCex = function(posIn, diameter, readable = 2.4, maxRows = 3L) {
  sizes = seq(3.5, 1, by = -0.05)
  rowsNeeded = vapply(sizes, function(cex) {
    max(dodgeRows(posIn, 1.02 * diameter(cex)))
  }, integer(1))

  for (r in seq_len(maxRows)) {
    fits = sizes[rowsNeeded <= r]
    if (length(fits) > 0L && fits[1] >= readable) {
      return(fits[1])
    }
  }
  fits = sizes[rowsNeeded <= maxRows]
  if (length(fits) > 0L) {
    return(fits[1])
  }
  1
}

#' Assign sorted points to rows so that none overlap
#'
#' Greedy first-fit: each point goes in the first row whose last point is
#' at least `gap` to its left, or in a new row if there is none.
#'
#' @param x Sorted positions.
#' @param gap Minimum distance between points in the same row.
#'
#' @return Integer row numbers, starting at 1.
#'
#' @noRd
dodgeRows = function(x, gap) {
  rows = integer(length(x))
  rowEnd = numeric(0)
  for (i in seq_along(x)) {
    r = which(x[i] - rowEnd >= gap)[1]
    if (is.na(r)) {
      r = length(rowEnd) + 1L
    }
    rowEnd[r] = x[i]
    rows[i] = r
  }
  rows
}

#' Black or white text, whichever reads better on a fill colour
#'
#' @param fill A colour.
#'
#' @return `"black"` or `"white"`.
#'
#' @noRd
inkOn = function(fill) {
  rgb = col2rgb(fill)[, 1] / 255
  if (sum(c(0.299, 0.587, 0.114) * rgb) > 0.6) {
    return("black")
  }
  "white"
}

#' Draw and label the tree nodes
#'
#' @param nodes Node data frame from `treeLayout()` with `yPos`.
#' @param col Group colours.
#' @param cex Character expansion for labels.
#'
#' @return `NULL`, invisibly.
#'
#' @noRd
drawTreeNodes = function(nodes, col, cex) {
  fill = rep("grey85", nrow(nodes))
  leaves = !nodes$split
  fill[leaves] = col[nodes$group[leaves]]
  points(nodes$xPos, nodes$yPos, pch = 21, bg = fill, cex = 1.5)

  for (i in seq_len(nrow(nodes))) {
    x = nodes$xPos[i]
    y = nodes$yPos[i]
    if (nodes$label[i] == "full") {
      text(x, y + 0.12, paste0("n = ", nodes$n[i]), pos = 4, cex = cex)
      text(x, y - 0.12, nodeStatLabel(nodes[i, ]), pos = 4, cex = cex)
    } else if (nodes$label[i] == "short") {
      text(x, y, paste0("n = ", nodes$n[i]), pos = 4, cex = cex)
    } else if (nodes$label[i] == "tiny") {
      text(x, y, nodes$n[i], pos = 4, cex = cex)
    }
  }
  invisible(NULL)
}

#' Plotmath label comparing lambda* with its critical value
#'
#' @param node A one-row node data frame from `skm2Tree()`.
#'
#' @return An expression, or `"not tested"` for untested nodes.
#'
#' @noRd
nodeStatLabel = function(node) {
  if (!node$tested) {
    return("not tested")
  }
  lam = formatStat(node$lambda)
  crit = formatStat(node$crit)
  ## R does not allow chained comparisons such as a == b > c, so the
  ## comparison is wrapped in plotmath's invisible grouping braces.
  if (node$split) {
    return(bquote(lambda^"*" == {
      .(lam) > .(crit)
    }))
  }
  bquote(lambda^"*" == {
    .(lam) <= .(crit)
  })
}
