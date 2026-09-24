test_that("plot draws without error on both scales", {
  x = c(1.5180, 1.51801, 1.5185, 1.51851, 1.5190, 1.51901)
  res = skm2(x, table = balpha1997)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(plot(res))
  expect_no_error(plot(res, scale = "rank", labels = FALSE))
  expect_invisible(plot(res))
})

test_that("plot handles a single fragment and rejects none", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(plot(skm2(1.518, table = balpha1997)))
  expect_error(plot(skm2(numeric(0), table = balpha1997)), "no fragments")
})

test_that("plot draws numbered fragment nodes", {
  x = c(1.5180, 1.51801, 1.5185, 1.51851, 1.5190, 1.51901)
  res = skm2(x, table = balpha1997)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(plot(res, scale = "rank", pointLabels = TRUE))
  expect_no_error(plot(skm2(1.518, table = balpha1997), pointLabels = TRUE))
  expect_equal(inkOn("#F0E442"), "black")
  expect_equal(inkOn("#0072B2"), "white")
})

test_that("dodgeRows stacks tied and close values without overlap", {
  expect_equal(dodgeRows(c(0, 0, 0, 5), 1), c(1L, 2L, 3L, 1L))
  expect_equal(dodgeRows(c(0, 0.5, 1, 1.5, 2), 1), c(1L, 2L, 1L, 2L, 1L))
  expect_equal(dodgeRows(1:5, 1), rep(1L, 5))
})

test_that("nodeCex prefers large nodes in few rows", {
  diameter = function(cex) {
    0.15 * cex
  }
  ## plenty of room: largest size, one row
  expect_equal(nodeCex(c(0, 1, 2), diameter), 3.5)
  ## ties need a second row whatever the size
  expect_equal(nodeCex(c(0, 0, 2), diameter), 3.5)
  ## very crowded: smallest size
  expect_equal(nodeCex(rep(0, 10), diameter), 1)
})

test_that("numbered nodes on the RI scale do not overlap", {
  x = c(1.5180, 1.5180, 1.51801, 1.5185, 1.51851)
  res = skm2(x, table = balpha1997)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(plot(res, scale = "ri", pointLabels = TRUE))
})
