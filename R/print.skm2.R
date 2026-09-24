#' Print an SKM2 grouping as a splitting tree
#'
#' Prints a summary line followed by the splitting tree. Each node shows the
#' number of fragments, their refractive index range and, for groups that
#' were tested, \eqn{\lambda^*} compared with its critical value. Leaves are
#' labelled with their group number. Groups of a single fragment are not
#' tested.
#'
#' @param x An object of class `skm2`, as returned by [skm2()].
#' @param digits Number of decimal places for refractive indices.
#' @param ... Not used.
#'
#' @return `x`, invisibly.
#'
#' @seealso [skm2()], [plot.skm2()]
#' @export
#' @examples
#' x = c(1.51800, 1.51801, 1.51803, 1.51830, 1.51832, 1.51833)
#' skm2(x, table = balpha1997)
print.skm2 = function(x, digits = 5, ...) {
  k = length(x$x)
  cat(sprintf(
    "SKM2 grouping: %d fragment%s, %d group%s (alpha = %s, sigma = %s)\n",
    k, pluralS(k), x$nGroups, pluralS(x$nGroups),
    format(x$alpha), format(x$sigma)
  ))
  if (k == 0L) {
    return(invisible(x))
  }

  cat("\n")
  nodes = skm2Tree(x)
  xs = sort(x$x)
  lines = vapply(seq_len(nrow(nodes)), function(i) {
    paste0(
      treePrefix(nodes, i),
      formatNode(nodes[i, ], xs, digits)
    )
  }, character(1))
  cat(lines, sep = "\n")
  invisible(x)
}

#' Plural suffix
#'
#' @param n A count.
#'
#' @return `"s"` unless `n` is 1.
#'
#' @noRd
pluralS = function(n) {
  if (n == 1L) {
    return("")
  }
  "s"
}

#' ASCII tree prefix for a node
#'
#' Builds the indentation and connector for node `i`, using `|--` for a
#' lower child and a backquote followed by `--` for an upper (last) child.
#' Only ASCII characters are used, so output is safe on any console.
#'
#' @param nodes Node data frame from `skm2Tree()`.
#' @param i Row of the node.
#'
#' @return A character string.
#'
#' @noRd
treePrefix = function(nodes, i) {
  if (is.na(nodes$parent[i])) {
    return("")
  }

  connector = "`-- "
  if (nodes$isLeft[i]) {
    connector = "|-- "
  }

  indent = character(0)
  a = nodes$parent[i]
  while (!is.na(nodes$parent[a])) {
    if (nodes$isLeft[a]) {
      indent = c("|   ", indent)
    } else {
      indent = c("    ", indent)
    }
    a = nodes$parent[a]
  }
  paste0(paste(indent, collapse = ""), connector)
}

#' Describe one tree node in a line of text
#'
#' @param node A one-row node data frame from `skm2Tree()`.
#' @param xs The sorted refractive indices.
#' @param digits Decimal places for refractive indices.
#'
#' @return A character string.
#'
#' @noRd
formatNode = function(node, xs, digits) {
  ri = xs[node$from:node$to]
  riText = formatC(min(ri), format = "f", digits = digits)
  if (node$n > 1L) {
    riText = paste0(
      riText, "-", formatC(max(ri), format = "f", digits = digits)
    )
  }
  text = sprintf("n = %d, RI %s", node$n, riText)

  if (node$tested) {
    comparison = "<="
    if (node$split) {
      comparison = ">"
    }
    text = sprintf(
      "%s, lambda* = %s %s %s", text, formatStat(node$lambda),
      comparison, formatStat(node$crit)
    )
  } else {
    text = paste0(text, ", not tested")
  }

  if (!node$split) {
    text = sprintf("%s -> group %d", text, node$group)
  }
  text
}

#' Format a test statistic or critical value
#'
#' @param v A number.
#'
#' @return The number rounded to 2 decimal places, as text.
#'
#' @noRd
formatStat = function(v) {
  formatC(v, format = "f", digits = 2, big.mark = ",")
}
