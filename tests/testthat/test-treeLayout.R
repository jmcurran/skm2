test_that("spreadPositions moves points apart by the least amount", {
  ## already far enough apart: unchanged
  expect_equal(spreadPositions(c(0, 2, 5), 1), c(0, 2, 5))
  ## a tied pair is split symmetrically about its mean
  expect_equal(spreadPositions(c(0, 0, 5), 1), c(-0.5, 0.5, 5))
  ## three tied points spread about their mean
  expect_equal(spreadPositions(c(1, 1, 1), 1), c(0, 1, 2))
  expect_equal(spreadPositions(3, 1), 3)
  out = spreadPositions(c(0, 0.1, 0.2, 3, 3.05), 0.5)
  expect_true(all(diff(out) >= 0.5 - 1e-12))
})

test_that("treeLayout leaves an uncrowded tree where it was", {
  x = c(1.51800, 1.51801, 1.51803, 1.51830, 1.51832, 1.51833)
  res = skm2(x, table = balpha1997)
  grDevices::pdf(NULL, width = 8, height = 6)
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::plot.new()
  tree = treeLayout(skm2Tree(res), sort(x), 1e-4, TRUE, 0.75)
  expect_equal(tree$nodes$xPos, tree$nodes$dataX)
  expect_equal(tree$nodes$label, rep("full", 3))
})

test_that("treeLayout separates crowded leaves and shortens labels", {
  x = c(1.515, 1.51801, 1.51802, 1.51803, 1.5181, 1.51811, 1.5182, 1.519)
  res = skm2(x, sigma = 1e-6, table = balpha1997)
  grDevices::pdf(NULL, width = 6, height = 6)
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::plot.new()
  tree = treeLayout(skm2Tree(res), sort(x), 1e-4, TRUE, 0.75)
  leaves = tree$nodes[!tree$nodes$split, ]
  expect_gt(nrow(leaves), 4)
  expect_true(all(diff(leaves$xPos) > 0))
  expect_false(all(tree$nodes$label == "full"))
  expect_no_error(plot(res, pointLabels = TRUE))
  expect_no_error(plot(res, scale = "rank", pointLabels = TRUE))
})

test_that("group labels are shortened and stacked only when crowded", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::plot.new()
  far = groupLabelLayout(c(0, 2, 4), 1:3)
  expect_equal(far$text, paste("Group", 1:3))
  expect_equal(far$row, rep(1L, 3))
  near = groupLabelLayout(c(0, 0.1, 0.2), 1:3)
  expect_equal(near$text, as.character(1:3))
  expect_gt(max(near$row), 1L)
})
