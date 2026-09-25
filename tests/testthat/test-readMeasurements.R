test_that("parseMeasurements splits on commas, spaces and new lines", {
  expect_equal(
    parseMeasurements("1.518, 1.519,1.52\n1.521  1.522"),
    c(1.518, 1.519, 1.52, 1.521, 1.522)
  )
  expect_error(parseMeasurements("1.518, abc"), "not numbers: abc")
  expect_error(parseMeasurements("  "), "No measurements")
})

test_that("guessMeasurementType tells RI from temperature", {
  expect_equal(guessMeasurementType(c(1.518, 1.52)), "ri")
  expect_equal(guessMeasurementType(c(85.1, 90.3)), "temperature")
  expect_equal(guessMeasurementType(c(1.518, 85.1)), "mixed")
})
