test_that("treeParents finds pre-order parents", {
  expect_equal(treeParents(c(0L, 1L, 2L, 2L, 1L)), c(NA, 1L, 2L, 2L, 1L))
})

test_that("the tree has 2G - 1 nodes and one leaf per group", {
  x = c(1.5180, 1.51801, 1.5185, 1.51851, 1.5190, 1.51901)
  res = skm2(x, table = balpha1997)
  nodes = skm2Tree(res)
  expect_equal(nrow(nodes), 2L * res$nGroups - 1L)
  expect_equal(sort(nodes$group[!nodes$split]), seq_len(res$nGroups))
  expect_true(is.na(nodes$parent[1]))
})

test_that("singleton groups appear as untested leaves", {
  x = c(1.5180, 1.51801, 1.51802, 1.5200)
  res = skm2(x, table = balpha1997)
  nodes = skm2Tree(res)
  single = nodes[nodes$n == 1L, ]
  expect_equal(nrow(single), 1L)
  expect_false(single$tested)
})

test_that("trees for 0 and 1 fragments", {
  expect_equal(nrow(skm2Tree(skm2(numeric(0), table = balpha1997))), 0L)
  one = skm2Tree(skm2(1.518, table = balpha1997))
  expect_equal(nrow(one), 1L)
  expect_equal(one$group, 1L)
})
