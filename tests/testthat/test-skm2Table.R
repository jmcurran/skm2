test_that("skm2Table() returns a usable table without prompting", {
  tab = suppressWarnings(skm2Table(ask = FALSE))
  expect_true(is.matrix(tab))
  expect_true(all(c("0.1", "0.05", "0.01") %in% colnames(tab)))
  expect_false(is.null(attr(tab, "source")))
})

test_that("balpha1997 data set is the original table", {
  expect_equal(dim(balpha1997), c(98L, 3L))
  expect_equal(unname(balpha1997["10", "0.05"]), 17.537937)
})

test_that("critTable data set has the expected layout", {
  expect_equal(dim(critTable), c(98L, 3L))
  expect_equal(colnames(critTable), c("0.1", "0.05", "0.01"))
  expect_equal(rownames(critTable), as.character(2:99))
})
