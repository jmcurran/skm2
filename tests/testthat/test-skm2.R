test_that("well separated groups are found, labelled by increasing RI", {
  s = 4e-5
  x = c(1.5200 + (0:4) * 0.1 * s, 1.5180 + (0:4) * 0.1 * s)
  res = skm2(x, table = balpha1997)
  expect_equal(res$nGroups, 2L)
  expect_equal(res$groups, rep(c(2L, 1L), each = 5))
  expect_s3_class(res, "skm2")
  expect_equal(res$x, x)
  expect_named(
    res$tests,
    c("depth", "from", "to", "n", "lambda", "crit", "splitAfter", "split")
  )
})

test_that("identical values form one group", {
  res = skm2(rep(1.518, 8), table = balpha1997)
  expect_equal(res$nGroups, 1L)
  expect_true(all(res$groups == 1L))
})

test_that("edge cases", {
  expect_equal(skm2(1.518, table = balpha1997)$groups, 1L)
  expect_equal(skm2(numeric(0), table = balpha1997)$nGroups, 0L)
  expect_error(skm2(c(1.518, NA), table = balpha1997))
})

test_that("a supplied table is used", {
  x = c(1.5180, 1.5181)
  big = matrix(1e6, 1, 1, dimnames = list("2", "0.01"))
  expect_equal(skm2(x, table = big)$nGroups, 1L)
  tiny = matrix(0, 1, 1, dimnames = list("2", "0.01"))
  expect_equal(skm2(x, table = tiny)$nGroups, 2L)
})
