test_that("fitCalibration recovers a known line", {
  temp = c(60, 75, 90, 105)
  cal = fitCalibration(temp, 1.54 - 2.5e-4 * temp + c(1, -1, -1, 1) * 1e-6)
  expect_equal(cal$intercept, 1.54)
  expect_equal(cal$slope, -2.5e-4)
  expect_equal(applyCalibration(80, cal), 1.54 - 2.5e-4 * 80)
  expect_match(formatCalibration(cal), "R\u00b2")
  expect_error(fitCalibration(1:3, 1:2), "same number")
  expect_error(fitCalibration(c(1, 1), c(1.5, 1.6)), "At least two")
})

test_that("calibrations can be saved, read and deleted", {
  path = file.path(withr::local_tempdir(), "sub", "cal.rds")
  expect_equal(readCalibrations(path), list())
  cal = fitCalibration(c(60, 90), c(1.53, 1.52))
  saveCalibration("lab A", cal, path)
  saveCalibration("lab B", list(intercept = 1.5, slope = 1e-4), path)
  cals = readCalibrations(path)
  expect_named(cals, c("lab A", "lab B"))
  expect_equal(cals[["lab A"]]$slope, cal$slope)
  expect_named(deleteCalibration("lab A", path), "lab B")
  expect_error(saveCalibration(" ", cal, path), "name")
})

test_that("readCalibrationIni reads the old Windows program's files", {
  path = withr::local_tempfile(fileext = ".ini")
  writeLines(c("Slope=-0.00037016", "Intercept= 1.54380000"), path)
  cal = readCalibrationIni(path)
  expect_equal(cal$intercept, 1.5438)
  expect_equal(cal$slope, -0.00037016)
  expect_equal(applyCalibration(70, cal), 1.5438 - 0.00037016 * 70)

  writeLines(c("[GRIM]", "; comment", "intercept = 1.5", "SLOPE=-3e-4"), path)
  expect_equal(readCalibrationIni(path)$slope, -3e-4)

  writeLines("Slope=-0.00037016", path)
  expect_error(readCalibrationIni(path), "'Intercept='")
})

test_that("the last calibration used can be saved and read back", {
  path = file.path(withr::local_tempdir(), "sub", "lastCalibration.rds")
  expect_null(readLastCalibration(path))
  expect_null(saveLastCalibration("Enter the intercept and slope.", "", path))
  expect_false(file.exists(path))

  saveLastCalibration(list(intercept = 1.5438, slope = -0.00037016), "", path)
  last = readLastCalibration(path)
  expect_equal(last$slope, -0.00037016)
  expect_equal(last$name, "")

  saveRDS("junk", path)
  expect_null(readLastCalibration(path))
  expect_equal(
    basename(lastCalibrationPath(file.path("x", "cal.rds"))),
    "lastCalibration.rds"
  )
})
