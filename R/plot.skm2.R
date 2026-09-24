#' Plot the SKM2 splitting tree
#'
#' Draws the splitting tree above a strip showing the fragments. Each node is
#' placed at the mean of its fragments and joined to its two subgroups when
#' it was split. Tested nodes are labelled with the number of fragments and
#' \eqn{\lambda^*} compared with its critical value. The fragments are drawn
#' along the bottom, coloured by group, with a bracket marking each group's
#' range.
#'
#' @param x An object of class `skm2`, as returned by [skm2()].
#' @param scale Horizontal scale: `"ri"` places fragments at their refractive
#'   indices, `"rank"` spaces them evenly in sorted order. `"rank"` is easier
#'   to read when some fragments are much closer together than others.
#' @param labels Label the nodes with \eqn{n} and \eqn{\lambda^*}?
#' @param col Colours for the groups, recycled if necessary. Defaults to
#'   [grDevices::hcl.colors()] with the `"Dark 3"` palette.
#' @param main Plot title.
#' @param cex Character expansion for the node labels.
#' @param ... Further graphical parameters passed to [graphics::plot.window()].
#'
#' @return `x`, invisibly.
#'
#' @seealso [skm2()], [print.skm2()]
#' @importFrom graphics plot.new plot.window segments points text axis title
#' @importFrom grDevices hcl.colors
#' @export
#' @examples
#' x = c(1.51800, 1.51801, 1.51803, 1.51830, 1.51832, 1.51833)
#' res = skm2(x, table = balpha1997)
#' plot(res)
#' plot(res, scale = "rank")
plot.skm2 = function(x, scale = c("ri", "rank"), labels = TRUE, col = NULL,
                     main = "SKM2 splitting tree", cex = 0.75, ...) {
  scale = match.arg(scale)
  k = length(x$x)
  if (k == 0L) {
    stop("There are no fragments to plot.", call. = FALSE)
  }

  nodes = skm2Tree(x)
  xs = sort(x$x)
  pos = xs
  xlab = "Refractive index"
  if (scale == "rank") {
    pos = seq_len(k)
    xlab = "Rank of refractive index"
  }

  if (is.null(col)) {
    col = hcl.colors(max(3L, x$nGroups), "Dark 3")
  }
  col = rep_len(col, x$nGroups)

  nodes$xPos = vapply(seq_len(nrow(nodes)), function(i) {
    mean(pos[nodes$from[i]:nodes$to[i]])
  }, numeric(1))
  nodes$yPos = -nodes$depth
  stripY = -(max(nodes$depth) + 1)

  width = diff(range(pos))
  if (width == 0) {
    if (scale == "ri") {
      width = 1e-4
    } else {
      width = 1
    }
  }
  xlim = range(pos) + c(-0.1, 0.35) * width

  plot.new()
  plot.window(xlim = xlim, ylim = c(stripY - 0.6, 0.5), ...)
  drawTreeEdges(nodes, stripY)
  drawStrip(nodes, pos, stripY, col)
  drawTreeNodes(nodes, col, labels, cex)

  axis(1)
  title(main = main, xlab = xlab)
  invisible(x)
}

#' Draw the edges of the splitting tree
#'
#' Split nodes are joined to their children with elbow connectors; leaves
#' are joined to their group's bracket with a dashed line.
#'
#' @param nodes Node data frame from `skm2Tree()` with `xPos` and `yPos`.
#' @param stripY Vertical position of the fragment strip.
#'
#' @return `NULL`, invisibly.
#'
#' @noRd
drawTreeEdges = function(nodes, stripY) {
  for (i in which(nodes$split)) {
    kids = which(nodes$parent == i)
    yMid = nodes$yPos[i] - 0.5
    segments(nodes$xPos[i], nodes$yPos[i], nodes$xPos[i], yMid)
    segments(min(nodes$xPos[kids]), yMid, max(nodes$xPos[kids]), yMid)
    segments(nodes$xPos[kids], yMid, nodes$xPos[kids], nodes$yPos[kids])
  }

  leaves = which(!nodes$split)
  segments(
    nodes$xPos[leaves], nodes$yPos[leaves],
    nodes$xPos[leaves], stripY + 0.3,
    lty = 3, col = "grey50"
  )
  invisible(NULL)
}

#' Draw the fragment strip with group brackets
#'
#' @param nodes Node data frame from `skm2Tree()` with `xPos` and `yPos`.
#' @param pos Horizontal positions of the sorted fragments.
#' @param stripY Vertical position of the strip.
#' @param col Group colours.
#'
#' @return `NULL`, invisibly.
#'
#' @noRd
drawStrip = function(nodes, pos, stripY, col) {
  leaves = which(!nodes$split)
  for (i in leaves) {
    g = nodes$group[i]
    p = pos[nodes$from[i]:nodes$to[i]]
    bracketY = stripY + 0.3
    segments(min(p), bracketY, max(p), bracketY, col = col[g], lwd = 2)
    segments(
      range(p), bracketY, range(p), bracketY - 0.1,
      col = col[g], lwd = 2
    )
    points(p, rep(stripY, length(p)), pch = 19, col = col[g])
    text(
      mean(p), stripY - 0.1, paste("Group", g),
      pos = 1, cex = 0.8, col = col[g]
    )
  }
  invisible(NULL)
}

#' Draw and label the tree nodes
#'
#' @param nodes Node data frame from `skm2Tree()` with `xPos` and `yPos`.
#' @param col Group colours.
#' @param labels Add labels?
#' @param cex Character expansion for labels.
#'
#' @return `NULL`, invisibly.
#'
#' @noRd
drawTreeNodes = function(nodes, col, labels, cex) {
  fill = rep("grey85", nrow(nodes))
  leaves = !nodes$split
  fill[leaves] = col[nodes$group[leaves]]
  points(nodes$xPos, nodes$yPos, pch = 21, bg = fill, cex = 1.5)

  if (!labels) {
    return(invisible(NULL))
  }

  for (i in seq_len(nrow(nodes))) {
    text(
      nodes$xPos[i], nodes$yPos[i] + 0.12, paste0("n = ", nodes$n[i]),
      pos = 4, cex = cex
    )
    text(
      nodes$xPos[i], nodes$yPos[i] - 0.12, nodeStatLabel(nodes[i, ]),
      pos = 4, cex = cex
    )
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
