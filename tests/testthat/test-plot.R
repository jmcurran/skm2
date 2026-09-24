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
