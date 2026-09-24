writeCsv = function(lines, fileext = ".csv") {
  path = withr::local_tempfile(fileext = fileext, .local_envir = parent.frame())
  writeLines(lines, path)
  path
}

sampleNames = function(samples) {
  vapply(samples, `[[`, character(1), "name")
}

test_that("a single column is one sample, with or without a header", {
  smp = readSamples(writeCsv(c("RI", "1.5180", "", "1.5181")))
  expect_length(smp, 1)
  expect_equal(smp[[1]]$name, "RI")
  expect_equal(smp[[1]]$value, c(1.5180, 1.5181))
  expect_true(is.na(smp[[1]]$type))

  smp = readSamples(writeCsv(c("85.2", "85.3", "90.1"), ".txt"))
  expect_equal(smp[[1]]$name, "Sample 1")
  expect_equal(smp[[1]]$value, c(85.2, 85.3, 90.1))
})

test_that("wide files give one sample per column", {
  ## no header: Sample 1, Sample 2; blank cells are skipped
  smp = readSamples(writeCsv(c("71.1,44.8", "71.2,", "70.8,44.9")))
  expect_equal(sampleNames(smp), c("Sample 1", "Sample 2"))
  expect_equal(smp[[2]]$value, c(44.8, 44.9))
  expect_equal(smp[[2]]$row, c(1L, 3L))

  ## header with a blank name, and a notes column that is ignored
  smp = readSamples(writeCsv(c(
    "C1,,R1,note", "71.1,44.8,71.4,ok", "71.2,44.9,71.3,"
  )))
  expect_equal(sampleNames(smp), c("C1", "Sample 2", "R1"))

  ## tab-separated text
  smp = readSamples(writeCsv(c("C1\tR1", "71.1\t71.4"), ".txt"))
  expect_equal(sampleNames(smp), c("C1", "R1"))

  expect_error(
    readSamples(writeCsv(c("C1,R1", "71.1,71.4", "71.2,abc"))),
    "'abc' \\(column 2 \\(R1\\), row 2\\)"
  )
})

test_that("long files are split by label, whatever the column order", {
  smp = readSamples(writeCsv(c(
    "Temp,notes,Label", "71.1,,C1", "44.8,x,R1", "71.2,,C1", ",,R1",
    "71.3,,R1"
  )))
  expect_equal(sampleNames(smp), c("C1", "R1"))
  expect_equal(smp[[1]]$value, c(71.1, 71.2))
  expect_equal(smp[[2]]$value, c(44.8, 71.3))
  expect_equal(smp[[2]]$row, c(2L, 5L))

  expect_error(
    readSamples(writeCsv(c("label,temp", "C1,71.1", ",71.2"))),
    "Row 2 has a temp but no label"
  )
})

test_that("the example files give the same samples in every format", {
  skip_if_not_installed("readxl")
  example = function(name) {
    readSamples(system.file("extdata", name, package = "skm2", mustWork = TRUE))
  }
  td3 = example("verify.td3")
  for (name in c(
    "verifyLong.csv", "verifyLong.xlsx", "verifyWide.csv", "verifyWide.xlsx"
  )) {
    smp = example(name)
    expect_equal(sampleNames(smp), sampleNames(td3), info = name)
    expect_equal(
      lapply(smp, `[[`, "value"), lapply(td3, `[[`, "value"),
      info = name
    )
  }
})

test_that("td3 files go to readTd3 and other types are refused", {
  td3Path = system.file("extdata", "johnston.td3", package = "skm2")
  expect_equal(sampleNames(readSamples(td3Path)), c("C1", "R1"))
  expect_error(readSamples(writeCsv("1", ".doc")), ".csv, .txt, .xlsx or .td3")
  expect_error(readSamples(writeCsv(c("", "  "))), "No measurements")
})
