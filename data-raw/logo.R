## Draws the hex logo, man/figures/logo.png: a splitting tree whose leaves
## are clusters of glass chips, coloured from skm2Palette().
## Run from the package root: source("data-raw/logo.R"). Needs 'ragg'.

hexVertices = function(r = 1) {
  a = pi / 2 + (0:5) * pi / 3
  list(x = r * cos(a), y = r * sin(a))
}

## An irregular shard: a polygon with random radii and angles, so each chip
## looks broken rather than cut
shard = function(x, y, size, nVert = sample(3:5, 1)) {
  a = sort(runif(nVert, -0.35, 0.35) + (seq_len(nVert) - 1) * 2 * pi / nVert)
  r = size * runif(nVert, 0.5, 1.1)
  ## stretch along a random direction, since chips are rarely round
  px = 1.35 * r * cos(a)
  py = 0.8 * r * sin(a)
  th = runif(1, 0, pi)
  list(x = x + px * cos(th) - py * sin(th), y = y + px * sin(th) + py * cos(th))
}

drawChips = function(x, y, col, n = 3, size = 0.07) {
  dx = list(0, c(-0.045, 0.05), c(-0.06, 0.06, 0))[[n]]
  dy = list(0, c(0.02, -0.04), c(0.03, 0.02, -0.08))[[n]]
  for (i in seq_len(n)) {
    s = shard(x + dx[i], y + dy[i], size * runif(1, 0.85, 1.1))
    polygon(s$x, s$y, col = adjustcolor(col, 0.85),
            border = adjustcolor("white", 0.7), lwd = 1.2)
    ## a highlight along one edge, as on a piece of glass
    segments(s$x[1], s$y[1], s$x[2], s$y[2],
             col = adjustcolor("white", 0.9), lwd = 2)
  }
}

## Draws a rectangular bracket from a parent at height yParent down to
## children at xs, ys, like plot.skm2()
bracket = function(x, yParent, xs, ys, col, lwd) {
  segments(min(xs), yParent, max(xs), yParent, col = col, lwd = lwd)
  segments(xs, yParent, xs, ys, col = col, lwd = lwd)
}

drawLogo = function(path = "man/figures/logo.png") {
  set.seed(1997)
  bg = "#17323F"
  edge = "#6FB7CC"
  line = "#F2F6F7"
  lwd = 4
  cols = c("#E69F00", "#56B4E9", "#009E73", "#CC79A7", "#D55E00")

  w = 1039
  h = 1200
  ragg::agg_png(path, width = w, height = h, background = "transparent",
                res = 300)
  on.exit(grDevices::dev.off())
  par(mar = rep(0, 4))
  plot.new()
  plot.window(xlim = c(-sqrt(3) / 2, sqrt(3) / 2), ylim = c(-1, 1),
              xaxs = "i", yaxs = "i", asp = 1)

  hex = hexVertices(0.985)
  polygon(hex$x, hex$y, col = bg, border = NA)

  ## a faint diagonal sheen, as on a pane of glass
  sheen = list(x = c(-0.86, -0.2, 0.25, -0.86), y = c(-0.1, 0.9, 0.9, -0.55))
  polygon(sheen$x, sheen$y, col = adjustcolor("white", 0.05), border = NA)

  ## the splitting tree: root, then {1, 2} versus {3, 4, 5}, and so on
  leafX = c(-0.56, -0.28, 0.02, 0.3, 0.58)
  leafY = -0.02
  yRoot = 0.62
  yLeft = 0.3
  yRight = 0.42
  yRR = 0.2
  xLeft = mean(leafX[1:2])
  xRR = mean(leafX[4:5])
  xRight = mean(c(leafX[3], xRR))
  xRoot = mean(c(xLeft, xRight))

  segments(xRoot, yRoot + 0.12, xRoot, yRoot, col = line, lwd = lwd)
  bracket(xRoot, yRoot, c(xLeft, xRight), c(yLeft, yRight), line, lwd)
  bracket(xLeft, yLeft, leafX[1:2], c(leafY, leafY), line, lwd)
  bracket(xRight, yRight, c(leafX[3], xRR), c(leafY, yRR), line, lwd)
  bracket(xRR, yRR, leafX[4:5], c(leafY, leafY), line, lwd)

  nodes = list(x = c(xRoot, xLeft, xRight, xRR),
               y = c(yRoot, yLeft, yRight, yRR))
  points(nodes$x, nodes$y, pch = 21, bg = bg, col = line, cex = 1.3,
         lwd = 3.5)

  nChips = c(3, 2, 3, 2, 3)
  for (i in seq_along(leafX)) {
    drawChips(leafX[i], leafY - 0.13, cols[i], nChips[i])
  }

  text(0, -0.55, "skm2", col = line, cex = 2.6, font = 2)

  polygon(hex$x, hex$y, col = NA, border = edge, lwd = 9)
  invisible(path)
}

dir.create("man/figures", showWarnings = FALSE, recursive = TRUE)
drawLogo()
