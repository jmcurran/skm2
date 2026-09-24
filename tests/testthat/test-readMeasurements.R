test_that("parseMeasurements splits on commas, spaces and new lines", {
  expect_equal(parseMeasurements("1.518, 1.519,1.52\n1.521  1.522"),
               c(1.518, 1.519, 1.52, 1.521, 1.522))
  expect_error(parseMeasurements("1.518, abc"), "not numbers: abc")
  expect_error(parseMeasurements("  "), "No measurements")
})

test_that("csv and txt files use the first column and skip a header", {
  path = withr::local_tempfile(fileext = ".csv")
  writeLines(c("RI,note", "1.5180,a", "", "1.5181,b"), path)
  expect_equal(readMeasurements(path), c(1.5180, 1.5181))

  path = withr::local_tempfile(fileext = ".txt")
  writeLines(c("85.2", "85.3", "90.1"), path)
  expect_equal(readMeasurements(path), c(85.2, 85.3, 90.1))
  expect_error(readMeasurements(path, "doc"), ".csv, .txt or .xlsx")
})

test_that("guessMeasurementType tells RI from temperature", {
  expect_equal(guessMeasurementType(c(1.518, 1.52)), "ri")
  expect_equal(guessMeasurementType(c(85.1, 90.3)), "temperature")
})
