td3Example = function(name) {
  system.file("extdata", name, package = "skm2", mustWork = TRUE)
}

test_that("readTd3 reads every sample in the example files", {
  samples = readTd3(td3Example("verify.td3"))
  expect_equal(
    vapply(samples, `[[`, character(1), "name"),
    c("C1", "C2", "C3", "R1", "R2", "R3")
  )
  expect_equal(
    vapply(samples, `[[`, character(1), "type"),
    rep(c("control", "recovered"), each = 3)
  )
  r2 = samples[[5]]
  expect_true(is.na(r2$notes))
  expect_equal(r2$row, c(1L, 2L, 3L, 5L, 6L, 7L))
  expect_equal(r2$temperature, c(71.48, 71.24, 71.16, 45.01, 44.79, 44.52))

  case = readTd3(td3Example("case.td3"))
  expect_length(case, 1)
  expect_equal(case[[1]]$name, "REC1")
  expect_length(case[[1]]$temperature, 66)
})

test_that("readTd3 accepts Windows line endings and notes", {
  path = withr::local_tempfile(fileext = ".td3")
  writeBin(charToRaw(paste0(
    "TD30\r\nR1\r\n1\r\nfrom the car\r\n",
    "  1   1  65.70\r\n  3   1  65.85\r\nEND\r\n"
  )), path)
  smp = readTd3(path)[[1]]
  expect_equal(smp$notes, "from the car")
  expect_equal(smp$row, c(1L, 3L))
  expect_equal(smp$temperature, c(65.70, 65.85))
})

test_that("readTd3 rejects malformed files", {
  path = withr::local_tempfile(fileext = ".td3")
  writeLines(c("TD31", "R1", "1", "None", "1 1 65.7", "END"), path)
  expect_error(readTd3(path), "not a .td3 file")

  ## A broken file seen in the old program's test data: no sample name
  writeLines(c("TD30", "END", "", "None", "1 1 1.00", "END"), path)
  expect_error(readTd3(path), "Line 4: the type of sample 'END' is 'None'")

  writeLines(c("TD30", "R1", "1", "None", "1 1 abc", "END"), path)
  expect_error(readTd3(path), "Line 5 is not")

  writeLines(c("TD30", "R1", "1", "None", "1 1 65.7"), path)
  expect_error(readTd3(path), "no END line")
})
