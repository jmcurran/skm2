test_that("print shows the summary line and the tree", {
  x = c(1.51800, 1.51801, 1.51803, 1.51830, 1.51832, 1.51833)
  res = skm2(x, table = balpha1997)
  out = capture.output(print(res))
  expect_match(out[1], "6 fragments, 2 groups", fixed = TRUE)
  expect_true(any(grepl("-> group 1", out, fixed = TRUE)))
  expect_true(any(grepl("-> group 2", out, fixed = TRUE)))
  expect_true(any(grepl("^\\|-- ", out)))
  expect_true(any(grepl("^`-- ", out)))
})

test_that("print returns its argument invisibly", {
  res = skm2(c(1.518, 1.5181), table = balpha1997)
  expect_invisible(print(res))
  expect_output(print(res), "SKM2 grouping")
})

test_that("print handles 0 and 1 fragments", {
  expect_output(print(skm2(numeric(0), table = balpha1997)), "0 fragments")
  expect_output(print(skm2(1.518, table = balpha1997)), "not tested")
})
